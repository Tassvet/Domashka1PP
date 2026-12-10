package backuplab

import java.nio.file.{Files, Path, StandardCopyOption}
import java.nio.file.attribute.FileTime
import scala.collection.mutable.ListBuffer

object RestoreService {
  // построение плана проверяет пути на диске, поэтому тоже выполняется внутри IO
  def plan(
      session: StorageSession,
      versionId: Int,
      destination: Path
  ): IO[Either[AppError, RestorePlan]] = {
    IO.delay {
      val versionExists = session.data.versions.exists(version => version.id == versionId)
      if (!versionExists) Left(AppError.VersionNotFound(versionId))
      else {
        val root = destination.toAbsolutePath.normalize()
        val revisions = revisionsForVersion(session.data.revisions, versionId)
        planFiles(session, root, revisions).map { items =>
          RestorePlan(versionId, root, items)
        }
      }
    }
  }

  private def revisionsForVersion(revisions: List[FileRevision], versionId: Int): List[FileRevision] = {
    val beforeOrAtVersion = revisions.filter(revision => revision.versionId <= versionId)
    val latest = ScanService.latestRevisions(beforeOrAtVersion)
    val activeFiles = latest.values.filterNot(revision => revision.changeType == ChangeType.DELETED)
    activeFiles.toList.sortBy(revision => (revision.sourceId, revision.relativePath))
  }

  private def planFiles(
      session: StorageSession,
      root: Path,
      revisions: List[FileRevision]
  ): Either[AppError, List[RestoreItem]] = {
    val items = ListBuffer.empty[RestoreItem]
    val remaining = revisions.iterator
    var error: Option[AppError] = None

    while (remaining.hasNext && error.isEmpty) {
      val revision = remaining.next()
      val sourceFolder = sourceFolderName(session, revision.sourceId)
      val item = for {
        folder <- FileHelper.safePath(root, sourceFolder)
        target <- FileHelper.safePath(folder, revision.relativePath)
      } yield RestoreItem(revision, target)

      item match {
        case Right(value) => items += value
        case Left(problem) => error = Some(problem)
      }
    }

    error match {
      case Some(problem) => Left(problem)
      case None => Right(items.toList)
    }
  }

  def restore(
      session: StorageSession,
      plan: RestorePlan,
      allowedOverwrites: Set[Path]
  ): IO[Either[AppError, RestoreResult]] = {
    IO.delay {
      prepareDestination(plan.destination).map { _ =>
        restoreFiles(session, plan, allowedOverwrites)
      }
    }
  }

  private def prepareDestination(destination: Path): Either[AppError, Unit] = {
    val created = FileHelper.attempt("создание папки восстановления", destination.toString) {
      Files.createDirectories(destination)
    }
    created.flatMap { _ =>
      if (Files.isWritable(destination)) Right(())
      else Left(AppError.DestinationUnavailable(destination.toString))
    }
  }

  private def restoreFiles(
      session: StorageSession,
      plan: RestorePlan,
      allowedOverwrites: Set[Path]
  ): RestoreResult = {
    var restored = 0
    var skipped = 0
    val problems = ListBuffer.empty[AppError]

    for (item <- plan.items) {
      val targetExists = Files.exists(item.target)
      if (targetExists && !allowedOverwrites.contains(item.target)) {
        skipped += 1
      } else {
        restoreOneFile(session, item, plan.destination) match {
          case Right(_) => restored += 1
          case Left(error) => problems += error
        }
      }
    }

    RestoreResult(restored, skipped, problems.toList)
  }

  private def restoreOneFile(session: StorageSession, item: RestoreItem, root: Path): Either[AppError, Unit] = {
    val revision = item.revision
    val expectedPath = root.relativize(item.target).toString
    val hashAlgorithm = session.data.hashAlgorithm

    for {
      target <- FileHelper.safePath(root, expectedPath)
      blockPath <- revision.dataFile.toRight(AppError.MissingData(revision.relativePath))
      stored <- FileHelper.safePath(session.workDirectory, blockPath)
      _ <- if (Files.isRegularFile(stored)) Right(()) else Left(AppError.MissingData(revision.relativePath))
      _ <- checkHash(stored, revision, hashAlgorithm)
      _ <- copyToTarget(stored, target, revision, hashAlgorithm)
    } yield ()
  }

  private def copyToTarget(
      stored: Path,
      target: Path,
      revision: FileRevision,
      hashAlgorithm: String
  ): Either[AppError, Unit] = {
    val temporaryFile = FileHelper.attempt("подготовка восстановления", target.toString) {
      val directory = target.getParent
      Files.createDirectories(directory)
      Files.createTempFile(directory, "restore-", ".part")
    }

    temporaryFile.flatMap { temporary =>
      try {
        for {
          _ <- FileHelper.attempt("восстановление файла", target.toString) {
            Files.copy(stored, temporary, StandardCopyOption.REPLACE_EXISTING)
          }
          _ <- checkHash(temporary, revision, hashAlgorithm)
          _ <- FileHelper.attempt("завершение восстановления", target.toString) {
            Files.move(temporary, target, StandardCopyOption.REPLACE_EXISTING)
            val modifiedTime = FileTime.fromMillis(revision.modifiedTime)
            Files.setLastModifiedTime(target, modifiedTime)
          }
        } yield ()
      } finally {
        FileHelper.attempt("удаление временного файла", temporary.toString) {
          Files.deleteIfExists(temporary)
        }
      }
    }
  }

  private def checkHash(
      file: Path,
      revision: FileRevision,
      hashAlgorithm: String
  ): Either[AppError, Unit] = {
    HashService.calculateNow(file, hashAlgorithm).flatMap { hash =>
      if (hash == revision.hash) Right(())
      else Left(AppError.HashMismatch(revision.relativePath))
    }
  }

  private def sourceFolderName(session: StorageSession, sourceId: Int): String = {
    val source = session.data.sources.find(item => item.id == sourceId)
    val path = source.flatMap(item => FileHelper.path(item.path).toOption)
    val fileName = path.flatMap(item => Option(item.getFileName))
    val name = fileName.map(_.toString).filter(_.nonEmpty).getOrElse("source")
    val safeName = name.replaceAll("[^a-zA-Zа-яА-Я0-9._-]", "_")
    s"${sourceId}_$safeName"
  }
}
