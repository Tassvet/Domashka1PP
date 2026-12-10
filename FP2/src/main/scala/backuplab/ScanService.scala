package backuplab

import java.nio.file.{Files, Path}
import java.nio.file.attribute.BasicFileAttributes
import scala.collection.mutable.ListBuffer

object ScanService {
  def scan(session: StorageSession): IO[ScanResult] = {
    IO.delay(scanNow(session))
  }

  private def scanNow(session: StorageSession): ScanResult = {
    val latest = latestRevisions(session.data.revisions)
    val enabledSources = session.data.sources.filter(source => source.enabled)
    val results = enabledSources.map { source =>
      scanSource(source, latest, session.data.hashAlgorithm)
    }

    val changes = results.flatMap(result => result.changes)
    val problems = results.flatMap(result => result.problems)
    ScanResult(changes, problems)
  }

  private def scanSource(
      source: BackupSource,
      latest: Map[(Int, String), FileRevision],
      hashAlgorithm: String
  ): ScanResult = {
    SourceService.collectFilesNow(source) match {
      case Left(error) => ScanResult(Nil, List(error))
      case Right(collected) =>
        val changes = ListBuffer.empty[FileChange]
        val problems = ListBuffer.from(collected.problems)

        for (file <- collected.files) {
          inspect(source, file, latest, hashAlgorithm) match {
            case Right(Some(change)) => changes += change
            case Right(None) => ()
            case Left(error) => problems += error
          }
        }

        // если каталог прочитан не целиком, пропавшие файлы могли остаться на диске
        if (collected.problems.isEmpty) {
          val seen = collected.files.map(file => SourceService.relativePathNow(source, file)).toSet
          changes ++= findDeletedFiles(source, latest, seen)
        }

        ScanResult(detectMoves(changes.toList), problems.toList)
    }
  }

  private def findDeletedFiles(
      source: BackupSource,
      latest: Map[(Int, String), FileRevision],
      seen: Set[String]
  ): List[FileChange] = {
    val previousFiles = latest.values.filter { revision =>
      revision.sourceId == source.id && revision.changeType != ChangeType.DELETED
    }
    val trackedFiles = previousFiles.filter { revision =>
      SourceService.isTracked(source, revision.relativePath)
    }
    val missingFiles = trackedFiles.filterNot(revision => seen.contains(revision.relativePath))

    missingFiles.map { revision =>
      FileChange(
        changeType = ChangeType.DELETED,
        sourceId = source.id,
        relativePath = revision.relativePath,
        absolutePath = None,
        size = revision.size,
        modifiedTime = revision.modifiedTime,
        hash = revision.hash,
        previousRelativePath = None
      )
    }.toList
  }

  private def inspect(
      source: BackupSource,
      path: Path,
      latest: Map[(Int, String), FileRevision],
      hashAlgorithm: String
  ): Either[AppError, Option[FileChange]] = {
    val relativePath = SourceService.relativePathNow(source, path)
    for {
      before <- readAttributes(path)
      hash <- HashService.calculateNow(path, hashAlgorithm)
      after <- readAttributes(path)
      sameSize = before.size() == after.size()
      sameModifiedTime = before.lastModifiedTime() == after.lastModifiedTime()
      _ <- if (sameSize && sameModifiedTime) Right(()) else Left(AppError.FileChanged(path.toString))
    } yield {
      val previousRevision = latest.get((source.id, relativePath))
      val kind = changeType(previousRevision, hash)
      kind.map { change =>
        FileChange(
          changeType = change,
          sourceId = source.id,
          relativePath = relativePath,
          absolutePath = Some(path.toString),
          size = after.size(),
          modifiedTime = after.lastModifiedTime().toMillis,
          hash = hash,
          previousRelativePath = None
        )
      }
    }
  }

  private def readAttributes(path: Path): Either[AppError, BasicFileAttributes] = {
    FileHelper.attempt("свойства файла", path.toString) {
      Files.readAttributes(path, classOf[BasicFileAttributes])
    }
  }

  private def changeType(previous: Option[FileRevision], hash: String): Option[ChangeType] = {
    previous match {
      case None => Some(ChangeType.ADDED)
      case Some(revision) if revision.changeType == ChangeType.DELETED => Some(ChangeType.ADDED)
      case Some(revision) if revision.hash != hash => Some(ChangeType.MODIFIED)
      case Some(_) => None
    }
  }

  def latestRevisions(revisions: List[FileRevision]): Map[(Int, String), FileRevision] = {
    val revisionsByPath = revisions.groupBy { revision =>
      (revision.sourceId, revision.relativePath)
    }
    revisionsByPath.map { case (fileKey, history) =>
      val latest = history.maxBy(revision => revision.versionId)
      (fileKey, latest)
    }
  }

  private def detectMoves(changes: List[FileChange]): List[FileChange] = {
    val added = changes.filter(change => change.changeType == ChangeType.ADDED)
    var unmatchedDeleted = changes.filter(change => change.changeType == ChangeType.DELETED)
    val otherChanges = changes.filter { change =>
      change.changeType != ChangeType.ADDED && change.changeType != ChangeType.DELETED
    }

    val addedOrMoved = ListBuffer.empty[FileChange]
    for (newFile <- added) {
      val previous = unmatchedDeleted.find { oldFile =>
        val sameSource = oldFile.sourceId == newFile.sourceId
        val sameSize = oldFile.size == newFile.size
        val sameHash = oldFile.hash == newFile.hash
        sameSource && sameSize && sameHash
      }
      previous match {
        case None =>
          addedOrMoved += newFile
        case Some(oldFile) =>
          // удалённый файл может соответствовать только одному новому пути
          unmatchedDeleted = unmatchedDeleted.filterNot(file => file == oldFile)
          val movedFile = newFile.copy(
            changeType = ChangeType.MOVED,
            previousRelativePath = Some(oldFile.relativePath)
          )
          addedOrMoved += movedFile
      }
    }

    otherChanges ++ unmatchedDeleted ++ addedOrMoved.toList
  }
}
