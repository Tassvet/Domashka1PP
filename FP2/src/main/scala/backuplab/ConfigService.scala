package backuplab

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.Properties
import scala.jdk.CollectionConverters.*
import scala.util.Using

object ConfigService {
  val defaultConfig = AppConfig(
    logFile = "backup.log",
    keyDirectory = "keys",
    defaultContainerName = "backup.store",
    checkOnStorageOpen = true,
    confirmBeforeBackup = true,
    confirmBeforeRestoreOverwrite = true,
    overwriteExistingWithoutConfirmation = false,
    maximumVersionsPerFile = 10,
    hashAlgorithm = "SHA-256",
    defaultExclusions = List("*.tmp", "*.log", "cache", "node_modules")
  )

  def loadOrCreate(path: Path): IO[Either[AppError, AppConfig]] =
    IO.delay(loadOrCreateNow(path))

  private def loadOrCreateNow(path: Path): Either[AppError, AppConfig] = {
    val prepared = FileHelper.attempt("подготовка конфигурации", path.toString) {
      if (!Files.exists(path)) {
        val text = """logFile=backup.log
          |keyDirectory=keys
          |defaultContainerName=backup.store
          |checkOnStorageOpen=true
          |confirmBeforeBackup=true
          |confirmBeforeRestoreOverwrite=true
          |overwriteExistingWithoutConfirmation=false
          |maximumVersionsPerFile=10
          |hashAlgorithm=SHA-256
          |defaultExclusions=*.tmp,*.log,cache,node_modules
          |""".stripMargin
        val directory = Option(path.toAbsolutePath.getParent)
        directory.foreach(parent => Files.createDirectories(parent))
        Files.writeString(path, text, StandardCharsets.UTF_8)
      }
    }
    prepared.flatMap(_ => loadNow(path))
  }

  def load(path: Path): IO[Either[AppError, AppConfig]] =
    IO.delay(loadNow(path))

  private def loadNow(path: Path): Either[AppError, AppConfig] = {
    readProperties(path).flatMap { properties =>
      val checked = for {
        logFile <- required(properties, "logFile")
        _ <- FileHelper.path(logFile)
        keyDirectory <- required(properties, "keyDirectory")
        name <- required(properties, "defaultContainerName")
        check <- boolean(properties, "checkOnStorageOpen")
        confirmBackup <- boolean(properties, "confirmBeforeBackup")
        confirmRestore <- boolean(properties, "confirmBeforeRestoreOverwrite")
        overwrite <- boolean(properties, "overwriteExistingWithoutConfirmation")
        limitText <- required(properties, "maximumVersionsPerFile")
        limit <- parseVersionLimit(limitText)
        hash <- required(properties, "hashAlgorithm").map(_.toUpperCase)
        _ <- if (Set("SHA-256", "SHA-512").contains(hash)) Right(())
             else Left(AppError.InvalidSetting("hashAlgorithm", hash))
        rulesText <- Option(properties.getProperty("defaultExclusions"))
          .toRight(AppError.MissingSetting("defaultExclusions"))
        rawRules = rulesText.split(",").toList
        trimmedRules = rawRules.map(rule => rule.trim)
        rules = trimmedRules.filter(rule => rule.nonEmpty)
        _ <- SourceService.validateExclusions(rules)
        directory <- FileHelper.path(keyDirectory)
        _ <- FileHelper.attempt("создание каталога ключей", keyDirectory) {
          Files.createDirectories(directory)
        }
        _ <- if (Files.isWritable(directory)) Right(())
             else Left(AppError.DestinationUnavailable(keyDirectory))
      } yield AppConfig(
        logFile = logFile,
        keyDirectory = keyDirectory,
        defaultContainerName = name,
        checkOnStorageOpen = check,
        confirmBeforeBackup = confirmBackup,
        confirmBeforeRestoreOverwrite = confirmRestore,
        overwriteExistingWithoutConfirmation = overwrite,
        maximumVersionsPerFile = limit,
        hashAlgorithm = hash,
        defaultExclusions = rules
      )
      checked.left.map {
        case error: AppError.IoFailure => error
        case error => AppError.InvalidConfig(List(error))
      }
    }
  }

  private def parseVersionLimit(text: String): Either[AppError, Int] = {
    text.toIntOption match {
      case Some(value) if value >= 1 => Right(value)
      case _ => Left(AppError.InvalidSetting("maximumVersionsPerFile", text))
    }
  }

  private def readProperties(path: Path): Either[AppError, Properties] = {
    FileHelper.attempt("чтение конфигурации", path.toString) {
      val lines = Files.readAllLines(path, StandardCharsets.UTF_8).asScala.toList
      val malformed = lines.zipWithIndex.collect {
        case (line, index) if malformedLine(line) =>
          AppError.InvalidSetting(s"строка ${index + 1}", line)
      }
      val properties = new Properties()
      Using.resource(Files.newBufferedReader(path, StandardCharsets.UTF_8))(properties.load)
      (properties, malformed)
    }.flatMap { case (properties, errors) =>
      if (errors.isEmpty) Right(properties) else Left(AppError.InvalidConfig(errors))
    }
  }

  private def malformedLine(line: String): Boolean = {
    val trimmed = line.trim
    val hasSetting = trimmed.nonEmpty && !trimmed.startsWith("#")
    hasSetting && !line.contains("=")
  }

  private def required(properties: Properties, name: String): Either[AppError, String] = {
    Option(properties.getProperty(name)).map(_.trim).filter(_.nonEmpty)
      .toRight(AppError.MissingSetting(name))
  }

  private def boolean(properties: Properties, name: String): Either[AppError, Boolean] = {
    required(properties, name).flatMap { value =>
      value.toLowerCase match {
        case "true" => Right(true)
        case "false" => Right(false)
        case _ => Left(AppError.InvalidSetting(name, value))
      }
    }
  }
}
