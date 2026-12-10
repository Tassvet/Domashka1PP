package backuplab

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

object KeyService {
  def defaultKeyPath(config: AppConfig, containerPath: Path): Path = {
    val keyDirectory = Paths.get(config.keyDirectory).toAbsolutePath.normalize()
    val containerName = containerPath.getFileName.toString
    keyDirectory.resolve(containerName + ".key")
  }

  def saveKey(config: AppConfig, containerPath: Path, key: Array[Byte]): IO[Either[AppError, Path]] =
    IO.delay(saveKeyNow(config, containerPath, key))

  private def saveKeyNow(config: AppConfig, containerPath: Path, key: Array[Byte]): Either[AppError, Path] = {
    val path = defaultKeyPath(config, containerPath)
    FileHelper.attempt("сохранение ключа", path.toString) {
      Files.createDirectories(path.getParent)
      val text = CryptoService.keyToText(key)
      Files.writeString(path, text, StandardCharsets.UTF_8)
      path
    }
  }

  def loadKey(path: Path): IO[Either[AppError, Array[Byte]]] =
    IO.delay(loadKeyNow(path))

  private def loadKeyNow(path: Path): Either[AppError, Array[Byte]] = {
    if (!Files.isRegularFile(path)) Left(AppError.FileUnavailable(path.toString))
    else FileHelper.attempt("чтение ключа", path.toString) {
      Files.readString(path, StandardCharsets.UTF_8)
    }.flatMap(CryptoService.textToKey)
  }
}
