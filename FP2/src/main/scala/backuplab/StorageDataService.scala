package backuplab

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.{Base64, Properties}
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

object StorageDataService {
  // эти разделители и порядок полей нужны для чтения старых контейнеров
  private val exclusionsSeparator = "\u001f"
  private val columnSeparator = "\t"

  private[backuplab] def saveNow(directory: Path, data: StorageData): Either[AppError, Unit] = {
    FileHelper.attempt("запись метаданных", directory.toString) {
      Files.createDirectories(directory.resolve("data"))
      val properties = new Properties()
      properties.setProperty("name", data.name)
      properties.setProperty("createdAt", data.createdAt)
      properties.setProperty("encrypted", data.encrypted.toString)
      properties.setProperty("hashAlgorithm", data.hashAlgorithm)
      properties.setProperty("nextSourceId", data.nextSourceId.toString)
      properties.setProperty("nextVersionId", data.nextVersionId.toString)
      Using.resource(Files.newBufferedWriter(directory.resolve("storage.properties"), StandardCharsets.UTF_8)) {
        writer => properties.store(writer, "BackupLab storage")
      }
      val sources = data.sources.sortBy(source => source.id).map(writeSource)
      val versions = data.versions.sortBy(version => version.id).map(writeVersion)
      val sortedRevisions = data.revisions.sortBy { revision =>
        (revision.versionId, revision.sourceId, revision.relativePath)
      }
      val revisions = sortedRevisions.map(writeRevision)

      writeLines(directory.resolve("sources.tsv"), sources)
      writeLines(directory.resolve("versions.tsv"), versions)
      writeLines(directory.resolve("revisions.tsv"), revisions)
    }
  }

  private def writeSource(source: BackupSource): String = {
    val exclusions = source.exclusions.mkString(exclusionsSeparator)
    val fields = List(
      source.id.toString,
      encode(source.path),
      source.includeSubdirectories.toString,
      encode(exclusions),
      source.enabled.toString,
      encode(source.lastSuccessfulBackup.getOrElse(""))
    )
    fields.mkString(columnSeparator)
  }

  private def writeVersion(version: BackupVersion): String = {
    val statusText = if (version.result == BackupStatus.Complete) "успешно" else "частично"
    val fields = List(
      version.id.toString,
      encode(version.createdAt),
      version.added.toString,
      version.modified.toString,
      version.deleted.toString,
      version.moved.toString,
      version.skipped.toString,
      version.writtenBytes.toString,
      encode(statusText),
      encode(version.comment.getOrElse(""))
    )
    fields.mkString(columnSeparator)
  }

  private def writeRevision(revision: FileRevision): String = {
    val fields = List(
      revision.sourceId.toString,
      encode(revision.relativePath),
      revision.versionId.toString,
      revision.changeType.toString,
      revision.size.toString,
      revision.modifiedTime.toString,
      revision.hash,
      encode(revision.dataFile.getOrElse(""))
    )
    fields.mkString(columnSeparator)
  }

  private[backuplab] def loadNow(directory: Path): Either[AppError, StorageData] = {
    val path = directory.resolve("storage.properties")
    for {
      properties <- FileHelper.attempt("чтение метаданных", path.toString) {
        val result = new Properties()
        Using.resource(Files.newBufferedReader(path, StandardCharsets.UTF_8))(result.load)
        result
      }
      name <- required(properties, "name")
      created <- required(properties, "createdAt")
      encrypted <- required(properties, "encrypted").flatMap(boolean)
      hash <- required(properties, "hashAlgorithm")
      _ <- if (Set("SHA-256", "SHA-512").contains(hash)) Right(())
           else Left(AppError.CorruptMetadata("hashAlgorithm"))
      sourceId <- required(properties, "nextSourceId").flatMap(integer)
      versionId <- required(properties, "nextVersionId").flatMap(integer)
      sources <- parseLines(directory.resolve("sources.tsv"), 6)(readSource)
      versions <- parseLines(directory.resolve("versions.tsv"), 10)(readVersion)
      revisions <- parseLines(directory.resolve("revisions.tsv"), 8)(readRevision)
      highestSourceId = sources.map(source => source.id).maxOption.getOrElse(0)
      highestVersionId = versions.map(version => version.id).maxOption.getOrElse(0)
      nextIdsAreValid = sourceId > highestSourceId && versionId > highestVersionId
      _ <- if (nextIdsAreValid) Right(()) else Left(AppError.CorruptMetadata("следующие номера"))
    } yield StorageData(
      name = name,
      createdAt = created,
      encrypted = encrypted,
      hashAlgorithm = hash,
      sources = sources,
      versions = versions,
      revisions = revisions,
      nextSourceId = sourceId,
      nextVersionId = versionId
    )
  }

  private def readSource(fields: Array[String]): Either[AppError, BackupSource] = {
    for {
      id <- integer(fields(0))
      path <- decode(fields(1))
      _ <- FileHelper.path(path).left.map(_ => AppError.CorruptMetadata("путь источника"))
      include <- boolean(fields(2))
      exclusions <- decode(fields(3))
      enabled <- boolean(fields(4))
      last <- decode(fields(5))
    } yield {
      val rules = if (exclusions.isEmpty) Nil else exclusions.split(exclusionsSeparator, -1).toList
      BackupSource(
        id = id,
        path = path,
        includeSubdirectories = include,
        exclusions = rules,
        enabled = enabled,
        lastSuccessfulBackup = optional(last)
      )
    }
  }

  private def readVersion(fields: Array[String]): Either[AppError, BackupVersion] = {
    for {
      id <- integer(fields(0))
      created <- decode(fields(1))
      added <- integer(fields(2))
      modified <- integer(fields(3))
      deleted <- integer(fields(4))
      moved <- integer(fields(5))
      skipped <- integer(fields(6))
      bytes <- long(fields(7))
      statusText <- decode(fields(8))
      status <- statusText match {
        case "успешно" => Right(BackupStatus.Complete)
        case "частично" => Right(BackupStatus.Partial)
        case _ => Left(AppError.CorruptMetadata("результат версии"))
      }
      comment <- decode(fields(9))
    } yield BackupVersion(
      id = id,
      createdAt = created,
      added = added,
      modified = modified,
      deleted = deleted,
      moved = moved,
      skipped = skipped,
      writtenBytes = bytes,
      result = status,
      comment = optional(comment)
    )
  }

  private def readRevision(fields: Array[String]): Either[AppError, FileRevision] = {
    for {
      sourceId <- integer(fields(0))
      relative <- decode(fields(1))
      version <- integer(fields(2))
      changeType = ChangeType.values.find(kind => kind.toString == fields(3))
      change <- changeType.toRight(AppError.CorruptMetadata("тип изменения"))
      size <- long(fields(4))
      modified <- long(fields(5))
      data <- decode(fields(7))
      _ <- if (relative.nonEmpty && (change == ChangeType.DELETED || data.nonEmpty)) Right(())
           else Left(AppError.CorruptMetadata("запись файла"))
    } yield FileRevision(
      sourceId = sourceId,
      relativePath = relative,
      versionId = version,
      changeType = change,
      size = size,
      modifiedTime = modified,
      hash = fields(6),
      dataFile = optional(data)
    )
  }

  private def parseLines[A](
      path: Path,
      expectedColumns: Int
  )(read: Array[String] => Either[AppError, A]): Either[AppError, List[A]] = {
    val loaded = FileHelper.attempt("чтение таблицы", path.toString) {
      Files.readAllLines(path, StandardCharsets.UTF_8).asScala
    }

    loaded.flatMap { lines =>
      val records = scala.collection.mutable.ListBuffer.empty[A]
      val nonEmptyLines = lines.iterator.filter(line => line.nonEmpty)
      var error: Option[AppError] = None

      while (nonEmptyLines.hasNext && error.isEmpty) {
        val line = nonEmptyLines.next()
        // -1 сохраняет пустые поля в конце строки
        val fields = line.split(columnSeparator, -1)
        if (fields.length != expectedColumns) {
          error = Some(AppError.CorruptMetadata(path.getFileName.toString))
        } else {
          read(fields) match {
            case Right(record) => records += record
            case Left(problem) => error = Some(problem)
          }
        }
      }

      error match {
        case Some(problem) => Left(problem)
        case None => Right(records.toList)
      }
    }
  }

  private def required(p: Properties, name: String): Either[AppError, String] = {
    Option(p.getProperty(name)).filter(_.nonEmpty).toRight(AppError.CorruptMetadata(name))
  }
  private def integer(text: String): Either[AppError, Int] =
    text.toIntOption.filter(_ >= 0).toRight(AppError.CorruptMetadata("целое число"))
  private def long(text: String): Either[AppError, Long] =
    text.toLongOption.filter(_ >= 0).toRight(AppError.CorruptMetadata("размер или время"))
  private def boolean(text: String): Either[AppError, Boolean] = text match {
    case "true" => Right(true)
    case "false" => Right(false)
    case _ => Left(AppError.CorruptMetadata("логическое значение"))
  }
  private def optional(text: String): Option[String] = Option(text).filter(_.nonEmpty)
  private def writeLines(path: Path, lines: List[String]): Unit = {
    Files.write(path, lines.asJava, StandardCharsets.UTF_8)
    ()
  }
  private def encode(text: String): String = {
    val bytes = text.getBytes(StandardCharsets.UTF_8)
    Base64.getEncoder.encodeToString(bytes)
  }
  private def decode(text: String): Either[AppError, String] = {
    val decodedText = Try {
      val bytes = Base64.getDecoder.decode(text)
      new String(bytes, StandardCharsets.UTF_8)
    }
    decodedText.toEither.left.map(_ => AppError.CorruptMetadata("Base64 в таблице"))
  }
}
