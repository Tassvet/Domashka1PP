package backuplab

import java.io.BufferedInputStream
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import scala.util.Using

object HashService {
  private val bufferSize = 8192

  def calculate(path: Path, algorithm: String): IO[Either[AppError, String]] =
    IO.delay(calculateNow(path, algorithm))

  private[backuplab] def calculateNow(path: Path, algorithm: String): Either[AppError, String] = {
    FileHelper.attempt("вычисление хеша", path.toString) {
      val digest = MessageDigest.getInstance(algorithm)
      val buffer = new Array[Byte](bufferSize)
      Using.resource(new BufferedInputStream(Files.newInputStream(path))) { input =>
        var bytesRead = input.read(buffer)
        // -1 — обозначение конца потока в Java, а не ошибка приложения
        while (bytesRead != -1) {
          digest.update(buffer, 0, bytesRead)
          bytesRead = input.read(buffer)
        }
      }
      val hashBytes = digest.digest()
      val hexParts = hashBytes.map { byte =>
        val unsignedByte = byte & 0xff
        f"$unsignedByte%02x"
      }
      hexParts.mkString
    }
  }
}
