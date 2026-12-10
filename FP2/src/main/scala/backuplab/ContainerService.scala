package backuplab

import java.io.{BufferedInputStream, BufferedOutputStream, DataInputStream, DataOutputStream, InputStream, OutputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.{AtomicMoveNotSupportedException, Files, Path, StandardCopyOption}
import java.util.zip.{ZipEntry, ZipInputStream, ZipOutputStream}
import javax.crypto.{CipherInputStream, CipherOutputStream}
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*

object ContainerService {
  private val magic = "BACKUPLAB1".getBytes(StandardCharsets.US_ASCII)
  private val formatVersion = 1

  def create(
      path: Path,
      name: String,
      encrypted: Boolean,
      key: Option[Array[Byte]],
      hashAlgorithm: String
  ): IO[Either[AppError, StorageSession]] = {
    IO.delay {
      for {
        _ <- validateNewContainer(encrypted, key, hashAlgorithm)
        directory <- createWorkDirectory(path)
        session <- createSession(path, directory, name, encrypted, key, hashAlgorithm)
      } yield session
    }
  }

  private def validateNewContainer(
      encrypted: Boolean,
      key: Option[Array[Byte]],
      hashAlgorithm: String
  ): Either[AppError, Unit] = {
    val validHashAlgorithm = hashAlgorithm == "SHA-256" || hashAlgorithm == "SHA-512"
    if (encrypted && key.isEmpty) Left(AppError.KeyRequired)
    else if (encrypted && key.exists(value => value.length != CryptoService.keySizeBytes)) Left(AppError.InvalidKey)
    else if (!validHashAlgorithm) Left(AppError.InvalidSetting("hashAlgorithm", hashAlgorithm))
    else Right(())
  }

  private def createSession(
      path: Path,
      directory: Path,
      name: String,
      encrypted: Boolean,
      key: Option[Array[Byte]],
      hashAlgorithm: String
  ): Either[AppError, StorageSession] = {
    val data = StorageData(
      name = name,
      createdAt = TimeHelper.now(),
      encrypted = encrypted,
      hashAlgorithm = hashAlgorithm,
      sources = Nil,
      versions = Nil,
      revisions = Nil,
      nextSourceId = 1,
      nextVersionId = 1
    )
    val session = new StorageSession(path.toAbsolutePath.normalize(), directory, encrypted, key, data)
    val result = saveNow(session).map(_ => session)
    clearDirectoryOnFailure(directory, result)
  }

  def open(path: Path, key: Option[Array[Byte]]): IO[Either[AppError, StorageSession]] = {
    IO.delay {
      if (!Files.isRegularFile(path)) Left(AppError.ContainerNotFound(path.toString))
      else {
        createWorkDirectory(path).flatMap { directory =>
          val result = for {
            encrypted <- extractContainer(path, directory, key)
            data <- StorageDataService.loadNow(directory)
            _ <- if (data.encrypted == encrypted) Right(()) else Left(AppError.CorruptMetadata("шифрование"))
          } yield new StorageSession(path.toAbsolutePath.normalize(), directory, encrypted, key, data)
          clearDirectoryOnFailure(directory, result)
        }
      }
    }
  }

  private def createWorkDirectory(path: Path): Either[AppError, Path] = {
    FileHelper.attempt("создание рабочей папки", path.toString) {
      Files.createTempDirectory("backuplab-")
    }
  }

  private def clearDirectoryOnFailure(
      directory: Path,
      result: Either[AppError, StorageSession]
  ): Either[AppError, StorageSession] = {
    if (result.isLeft) FileHelper.deleteDirectoryNow(directory)
    result
  }

  def isEncrypted(path: Path): IO[Either[AppError, Boolean]] = {
    IO.delay {
      if (!Files.isRegularFile(path)) Left(AppError.ContainerNotFound(path.toString))
      else {
        val opened = openInput(path, "открытие заголовка")
        opened.flatMap { input =>
          try readHeader(input)
          finally input.close()
        }
      }
    }
  }

  private def openInput(path: Path, operation: String): Either[AppError, DataInputStream] = {
    FileHelper.attempt(operation, path.toString) {
      val input = Files.newInputStream(path)
      new DataInputStream(new BufferedInputStream(input))
    }
  }

  // вызывается из уже запущенного IO при создании контейнера, копировании и изменении источников
  private[backuplab] def saveNow(session: StorageSession): Either[AppError, Unit] = {
    val directory = session.containerPath.getParent
    if (!Files.isDirectory(directory) || !Files.isWritable(directory)) {
      Left(AppError.DestinationUnavailable(directory.toString))
    } else {
      for {
        _ <- StorageDataService.saveNow(session.workDirectory, session.data)
        temporary <- FileHelper.attempt("подготовка записи", directory.toString) {
          Files.createTempFile(directory, ".backuplab-", ".tmp")
        }
        _ <- writeAndReplace(session, temporary)
      } yield ()
    }
  }

  private def writeAndReplace(session: StorageSession, temporary: Path): Either[AppError, Unit] = {
    try {
      for {
        _ <- writeContainer(session, temporary)
        _ <- replaceContainer(temporary, session.containerPath)
      } yield ()
    } finally {
      FileHelper.attempt("удаление временного контейнера", temporary.toString) {
        Files.deleteIfExists(temporary)
      }
    }
  }

  private def replaceContainer(temporary: Path, target: Path): Either[AppError, Unit] = {
    FileHelper.attempt("замена контейнера", target.toString) {
      try {
        Files.move(temporary, target, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
      } catch {
        case _: AtomicMoveNotSupportedException =>
          Files.move(temporary, target, StandardCopyOption.REPLACE_EXISTING)
      }
      ()
    }
  }

  def close(session: StorageSession): IO[Unit] = {
    IO.delay(FileHelper.deleteDirectoryNow(session.workDirectory))
  }

  private def writeContainer(session: StorageSession, target: Path): Either[AppError, Unit] = {
    val opened = FileHelper.attempt("открытие контейнера для записи", target.toString) {
      val file = Files.newOutputStream(target)
      new DataOutputStream(new BufferedOutputStream(file))
    }
    opened.flatMap { output =>
      try {
        for {
          _ <- writeHeader(output, target, session.encrypted)
          payload <- openPayloadForWriting(output, target, session)
          _ <- writeZip(session.workDirectory, payload)
        } yield ()
      } finally output.close()
    }
  }

  private def writeHeader(output: DataOutputStream, target: Path, encrypted: Boolean): Either[AppError, Unit] = {
    FileHelper.attempt("запись заголовка", target.toString) {
      output.write(magic)
      output.writeInt(formatVersion)
      output.writeBoolean(encrypted)
    }
  }

  private def openPayloadForWriting(
      output: DataOutputStream,
      target: Path,
      session: StorageSession
  ): Either[AppError, OutputStream] = {
    if (!session.encrypted) Right(output)
    else {
      session.key match {
        case None => Left(AppError.KeyRequired)
        case Some(key) =>
          FileHelper.attempt("подготовка шифрования", target.toString) {
            val iv = CryptoService.generateIvNow()
            output.writeInt(iv.length)
            output.write(iv)
            output.flush()
            val cipher = CryptoService.encryptionCipher(key, iv)
            new CipherOutputStream(output, cipher)
          }
      }
    }
  }

  private def extractContainer(path: Path, directory: Path, key: Option[Array[Byte]]): Either[AppError, Boolean] = {
    openInput(path, "открытие контейнера").flatMap { input =>
      try {
        for {
          encrypted <- readHeader(input)
          _ <- if (encrypted) extractEncryptedZip(input, directory, key) else extractZip(input, directory)
        } yield encrypted
      } finally input.close()
    }
  }

  private def extractEncryptedZip(
      input: DataInputStream,
      directory: Path,
      key: Option[Array[Byte]]
  ): Either[AppError, Unit] = {
    key match {
      case None => Left(AppError.KeyRequired)
      case Some(value) if value.length != CryptoService.keySizeBytes => Left(AppError.InvalidKey)
      case Some(value) =>
        for {
          iv <- readIv(input)
          temporary <- FileHelper.attempt("подготовка расшифровки", "контейнер") {
            Files.createTempFile("backuplab-", ".zip")
          }
          _ <- decryptAndExtract(input, directory, temporary, value, iv)
        } yield ()
    }
  }

  private def readIv(input: DataInputStream): Either[AppError, Array[Byte]] = {
    for {
      length <- FileHelper.attempt("чтение IV", "контейнер")(input.readInt())
      _ <- if (length == CryptoService.ivSizeBytes) Right(()) else Left(AppError.InvalidContainer)
      iv <- FileHelper.attempt("чтение IV", "контейнер") {
        val bytes = new Array[Byte](length)
        input.readFully(bytes)
        bytes
      }
    } yield iv
  }

  private def decryptAndExtract(
      input: DataInputStream,
      directory: Path,
      temporary: Path,
      key: Array[Byte],
      iv: Array[Byte]
  ): Either[AppError, Unit] = {
    try {
      // расшифровка читает поток до конца и проверяет его подлинность до распаковки
      val decrypted = FileHelper.attempt("расшифровка", "контейнер") {
        val cipher = CryptoService.decryptionCipher(key, iv)
        val cipherInput = new CipherInputStream(input, cipher)
        try Files.copy(cipherInput, temporary, StandardCopyOption.REPLACE_EXISTING)
        finally cipherInput.close()
      }

      decrypted match {
        case Left(_) => Left(AppError.CannotDecrypt)
        case Right(_) =>
          val opened = FileHelper.attempt("открытие ZIP", "контейнер") {
            Files.newInputStream(temporary)
          }
          opened.flatMap { zip =>
            try extractZip(zip, directory)
            finally zip.close()
          }
      }
    } finally {
      FileHelper.attempt("удаление временного ZIP", temporary.toString) {
        Files.deleteIfExists(temporary)
      }
    }
  }

  private def readHeader(input: DataInputStream): Either[AppError, Boolean] = {
    val header = FileHelper.attempt("чтение заголовка", "контейнер") {
      val bytes = new Array[Byte](magic.length)
      input.readFully(bytes)
      val version = input.readInt()
      val encrypted = input.readBoolean()
      (bytes, version, encrypted)
    }

    header match {
      case Left(_) => Left(AppError.InvalidContainer)
      case Right((bytes, version, encrypted)) =>
        if (!java.util.Arrays.equals(bytes, magic)) Left(AppError.InvalidContainer)
        else if (version != formatVersion) Left(AppError.UnsupportedFormat(version))
        else Right(encrypted)
    }
  }

  private def writeZip(directory: Path, output: OutputStream): Either[AppError, Unit] = {
    FileHelper.attempt("упаковка ZIP", directory.toString) {
      val zip = new ZipOutputStream(new BufferedOutputStream(output))
      try {
        val entries = Files.walk(directory)
        try {
          for (path <- entries.iterator().asScala if Files.isRegularFile(path)) {
            val entryName = directory.relativize(path).toString.replace('\\', '/')
            zip.putNextEntry(new ZipEntry(entryName))
            Files.copy(path, zip)
            zip.closeEntry()
          }
        } finally entries.close()
      } finally zip.close()
    }
  }

  private def extractZip(input: InputStream, directory: Path): Either[AppError, Unit] = {
    val opened = FileHelper.attempt("открытие ZIP", "контейнер") {
      new ZipInputStream(new BufferedInputStream(input))
    }
    opened.flatMap { zip =>
      try extractEntries(zip, directory)
      finally zip.close()
    }
  }

  @tailrec
  private def extractEntries(zip: ZipInputStream, directory: Path): Either[AppError, Unit] = {
    val nextEntry = FileHelper.attempt("чтение ZIP", "контейнер") {
      Option(zip.getNextEntry())
    }

    nextEntry match {
      case Left(error) => Left(error)
      case Right(None) => Right(())
      case Right(Some(entry)) =>
        extractEntry(zip, directory, entry) match {
          case Left(error) => Left(error)
          case Right(_) => extractEntries(zip, directory)
        }
    }
  }

  private def extractEntry(zip: ZipInputStream, directory: Path, entry: ZipEntry): Either[AppError, Unit] = {
    FileHelper.safePath(directory, entry.getName).flatMap { target =>
      FileHelper.attempt("распаковка ZIP", entry.getName) {
        if (entry.isDirectory) Files.createDirectories(target)
        else {
          Option(target.getParent).foreach(parent => Files.createDirectories(parent))
          Files.copy(zip, target, StandardCopyOption.REPLACE_EXISTING)
        }
        zip.closeEntry()
      }
    }
  }
}
