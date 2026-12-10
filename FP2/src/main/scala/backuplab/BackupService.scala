package backuplab

import java.nio.file.{Files, Path, StandardCopyOption}
import java.nio.file.attribute.BasicFileAttributes
import scala.jdk.CollectionConverters.*

object BackupService {
  private case class SavedFile(revision: FileRevision, writtenBytes: Long)
  private case class PreparedChange(
      changeType: ChangeType, revisions: List[FileRevision], writtenBytes: Long
  )

  def createBackup(session: StorageSession, scan: ScanResult, comment: Option[String],
      config: AppConfig): IO[Either[AppError, BackupResult]] =
    IO.delay(createBackupNow(session, scan, comment, config))

  private def createBackupNow(session: StorageSession, scan: ScanResult, comment: Option[String],
      config: AppConfig): Either[AppError, BackupResult] = {
    if (scan.changes.isEmpty) Left(AppError.NoChanges)
    else checkFreeSpace(session, scan).flatMap { _ =>
      backupChanges(session, scan, comment, config.maximumVersionsPerFile)
    }
  }

  private def backupChanges(session: StorageSession, scan: ScanResult, comment: Option[String],
      versionLimit: Int): Either[AppError, BackupResult] = {
    val versionId = session.data.nextVersionId
    val preparedChanges = scan.changes.map { change =>
      prepareChange(session, change, versionId)
    }
    // сохраняем результаты всех файлов, даже если некоторые обработать не удалось
    val successfulChanges = preparedChanges.collect { case Right(change) => change }
    val fileErrors = preparedChanges.collect { case Left(error) => error }
    val problems = scan.problems ++ fileErrors
    val revisions = successfulChanges.flatMap(change => change.revisions)

    if (revisions.isEmpty) Left(AppError.NothingSaved(problems))
    else {
      val version = buildVersion(versionId, successfulChanges, problems.size, comment)
      val newData = addVersion(session.data, version, revisions, versionLimit)
      saveVersion(session, newData).map { _ =>
        // новая версия уже сохранена, поэтому ошибка очистки только добавляется к отчёту
        val cleanup = for {
          _ <- removeUnusedDataFiles(session)
          _ <- ContainerService.saveNow(session)
        } yield ()

        val allProblems = cleanup match {
          case Right(_) => problems
          case Left(error) => problems :+ error
        }
        BackupResult(
          versionId = version.id,
          added = version.added,
          modified = version.modified,
          deleted = version.deleted,
          moved = version.moved,
          skipped = version.skipped,
          writtenBytes = version.writtenBytes,
          problems = allProblems
        )
      }
    }
  }

  private def buildVersion(id: Int, changes: List[PreparedChange], skipped: Int,
      comment: Option[String]): BackupVersion = {
    val status = if (skipped == 0) BackupStatus.Complete else BackupStatus.Partial
    BackupVersion(
      id = id,
      createdAt = TimeHelper.now(),
      added = changes.count(_.changeType == ChangeType.ADDED),
      modified = changes.count(_.changeType == ChangeType.MODIFIED),
      deleted = changes.count(_.changeType == ChangeType.DELETED),
      moved = changes.count(_.changeType == ChangeType.MOVED),
      skipped = skipped,
      writtenBytes = changes.map(_.writtenBytes).sum,
      result = status,
      comment = comment
    )
  }

  private def addVersion(data: StorageData, version: BackupVersion, revisions: List[FileRevision],
      versionLimit: Int): StorageData = {
    val changedSourceIds = revisions.map(_.sourceId).toSet
    val allRevisions = data.revisions ++ revisions
    val keptRevisions = keepRecent(allRevisions, versionLimit)
    val sources = data.sources.map { source =>
      if (changedSourceIds.contains(source.id)) source.copy(lastSuccessfulBackup = Some(version.createdAt))
      else source
    }
    data.copy(
      sources = sources,
      versions = data.versions :+ version,
      revisions = keptRevisions,
      nextVersionId = version.id + 1
    )
  }

  private def saveVersion(session: StorageSession, newData: StorageData): Either[AppError, Unit] = {
    val previousData = session.data
    session.data = newData
    ContainerService.saveNow(session) match {
      case Left(error) =>
        session.data = previousData
        Left(error)
      case Right(_) => Right(())
    }
  }

  private def prepareChange(session: StorageSession, change: FileChange,
      versionId: Int): Either[AppError, PreparedChange] = {
    // перемещение добавляет новый путь и записывает удаление старого
    change.changeType match {
      case ChangeType.DELETED =>
        val revision = deletedRevision(change, versionId, change.relativePath)
        Right(PreparedChange(ChangeType.DELETED, List(revision), 0L))
      case ChangeType.MOVED =>
        for {
          oldPath <- change.previousRelativePath.toRight(AppError.CorruptMetadata("старый путь перемещения"))
          saved <- saveFileRevision(session, change, versionId, ChangeType.ADDED)
        } yield {
          val oldRevision = deletedRevision(change, versionId, oldPath)
          PreparedChange(ChangeType.MOVED, List(saved.revision, oldRevision), saved.writtenBytes)
        }
      case ChangeType.ADDED | ChangeType.MODIFIED =>
        saveFileRevision(session, change, versionId, change.changeType).map { saved =>
          PreparedChange(change.changeType, List(saved.revision), saved.writtenBytes)
        }
    }
  }

  private def saveFileRevision(session: StorageSession, change: FileChange, versionId: Int,
      kind: ChangeType): Either[AppError, SavedFile] = {
    for {
      sourceText <- change.absolutePath.toRight(AppError.CorruptMetadata("исходный путь"))
      source <- FileHelper.path(sourceText)
      before <- checkSourceFile(source, sourceText, change, session.data.hashAlgorithm)
      blockPath = s"data/${change.hash}.bin"
      stored <- FileHelper.safePath(session.workDirectory, blockPath)
      canReuseBlock <- hasMatchingBlock(stored, change.hash, session.data.hashAlgorithm)
      writtenBytes <- {
        if (canReuseBlock) Right(0L)
        else copyChecked(session, source, stored, change, before)
      }
    } yield {
      val revision = FileRevision(
        sourceId = change.sourceId,
        relativePath = change.relativePath,
        versionId = versionId,
        changeType = kind,
        size = change.size,
        modifiedTime = change.modifiedTime,
        hash = change.hash,
        dataFile = Some(blockPath)
      )
      SavedFile(revision, writtenBytes)
    }
  }

  private def checkSourceFile(source: Path, sourceText: String, change: FileChange,
      hashAlgorithm: String): Either[AppError, BasicFileAttributes] = {
    val readableFile = Files.isRegularFile(source) && Files.isReadable(source)
    if (!readableFile) Left(AppError.FileUnavailable(sourceText))
    else {
      for {
        attributes <- FileHelper.attempt("проверка перед копированием", sourceText) {
          Files.readAttributes(source, classOf[BasicFileAttributes])
        }
        currentHash <- HashService.calculateNow(source, hashAlgorithm)
        sameSize = attributes.size() == change.size
        sameContent = currentHash == change.hash
        _ <- {
          if (sameSize && sameContent) Right(())
          else Left(AppError.FileChanged(sourceText))
        }
      } yield attributes
    }
  }

  private def hasMatchingBlock(block: Path, expectedHash: String,
      hashAlgorithm: String): Either[AppError, Boolean] = {
    if (!Files.isRegularFile(block)) Right(false)
    else HashService.calculateNow(block, hashAlgorithm).map(hash => hash == expectedHash)
  }

  private def copyChecked(session: StorageSession, source: Path, stored: Path, change: FileChange,
                           before: BasicFileAttributes): Either[AppError, Long] = {
    val blockDirectory = stored.getParent
    val tempFile = FileHelper.attempt("подготовка блока", stored.toString) {
      Files.createDirectories(blockDirectory)
      Files.createTempFile(blockDirectory, "copy-", ".part")
    }

    tempFile.flatMap { temporary =>
      try {
        for {
          after <- FileHelper.attempt("копирование файла", source.toString) {
            Files.copy(source, temporary, StandardCopyOption.REPLACE_EXISTING)
            Files.readAttributes(source, classOf[BasicFileAttributes])
          }
          copiedHash <- HashService.calculateNow(temporary, session.data.hashAlgorithm)
          sameSize = before.size() == after.size()
          sameModifiedTime = before.lastModifiedTime() == after.lastModifiedTime()
          sameContent = copiedHash == change.hash
          _ <- if (sameSize && sameModifiedTime && sameContent) Right(())
               else Left(AppError.FileChanged(source.toString))
          _ <- FileHelper.attempt("сохранение блока", stored.toString) {
            Files.move(temporary, stored, StandardCopyOption.REPLACE_EXISTING)
          }
        } yield change.size
      } finally {
        FileHelper.attempt("удаление временного блока", temporary.toString) {
          Files.deleteIfExists(temporary)
        }
      }
    }
  }

  private def deletedRevision(change: FileChange, version: Int, path: String): FileRevision =
    FileRevision(
      sourceId = change.sourceId,
      relativePath = path,
      versionId = version,
      changeType = ChangeType.DELETED,
      size = change.size,
      modifiedTime = change.modifiedTime,
      hash = change.hash,
      dataFile = None
    )

  private def keepRecent(revisions: List[FileRevision], limit: Int): List[FileRevision] = {
    val revisionsByFile = revisions.groupBy { revision =>
      (revision.sourceId, revision.relativePath)
    }

    val histories = revisionsByFile.values
    histories.flatMap { fileRevisions =>
      val sorted = fileRevisions.sortBy(_.versionId)
      val recent = sorted.takeRight(limit)
      val endsWithDeletion = recent.lastOption.exists(_.changeType == ChangeType.DELETED)

      // если последняя запись отмечает удаление, сохраняем и последнюю версию с содержимым
      if (endsWithDeletion) {
        val lastContent = sorted.findLast(_.changeType != ChangeType.DELETED)
        lastContent match {
          case Some(content) if !recent.contains(content) => content :: recent
          case _ => recent
        }
      } else recent
    }.toList
  }

  private def removeUnusedDataFiles(session: StorageSession): Either[AppError, Unit] = {
    val usedBlockPaths = session.data.revisions.flatMap(revision => revision.dataFile).toSet
    val blockDirectory = session.workDirectory.resolve("data")
    FileHelper.attempt("очистка старых блоков", blockDirectory.toString) {
      val entries = Files.list(blockDirectory)
      try {
        for (file <- entries.iterator().asScala) {
          val relativePath = s"data/${file.getFileName}"
          if (Files.isRegularFile(file) && !usedBlockPaths.contains(relativePath)) {
            Files.deleteIfExists(file)
          }
        }
      } finally entries.close()
    }
  }

  private def checkFreeSpace(session: StorageSession, scan: ScanResult): Either[AppError, Unit] = {
    val containerPath = session.containerPath
    val diskSpace = FileHelper.attempt("проверка места", containerPath.toString) {
      val containerSize = if (Files.exists(containerPath)) Files.size(containerPath) else 0L
      val freeNearContainer = Files.getFileStore(containerPath.getParent).getUsableSpace
      val freeInWorkDirectory = Files.getFileStore(session.workDirectory).getUsableSpace
      (containerSize, freeNearContainer, freeInWorkDirectory)
    }

    diskSpace.flatMap { case (containerSize, freeNearContainer, freeInWorkDirectory) =>
      val changedFilesBytes = scan.dataSize
      val safetyMarginBytes = 10L * 1024 * 1024
      val requiredBytes = containerSize + changedFilesBytes + safetyMarginBytes

      if (freeNearContainer < requiredBytes) {
        Left(AppError.NotEnoughSpace(requiredBytes, freeNearContainer))
      } else if (freeInWorkDirectory < changedFilesBytes) {
        Left(AppError.NotEnoughSpace(changedFilesBytes, freeInWorkDirectory))
      } else Right(())
    }
  }
}
