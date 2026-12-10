
package backuplab

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths, StandardOpenOption}
import scala.util.control.NonFatal

class LogService(private var logPath: Path) {
  private var lastError: Option[AppError] = None

  def updatePath(newPath: String): IO[Unit] = IO.delay {
    logPath = Paths.get(newPath)
  }

  def info(message: String): IO[Unit] = IO.delay(write("INFO", message))

  def warning(message: String): IO[Unit] = IO.delay(write("WARNING", message))

  def takeLastError(): IO[Option[AppError]] = IO.delay {
    val error = lastError
    lastError = None
    error
  }

  private def write(level: String, message: String): Unit = {
    try {
      val directory = Option(logPath.toAbsolutePath.getParent)
      directory.foreach(parent => Files.createDirectories(parent))
      val time = TimeHelper.now()
      val line = s"$time [$level] $message" + System.lineSeparator()
      Files.writeString(
        logPath,
        line,
        StandardCharsets.UTF_8,
        StandardOpenOption.CREATE,
        StandardOpenOption.APPEND
      )
    } catch {
      case NonFatal(error) =>
        val reason = error.getClass.getSimpleName
        lastError = Some(AppError.IoFailure("запись журнала", logPath.toString, reason))
    }
  }
}

