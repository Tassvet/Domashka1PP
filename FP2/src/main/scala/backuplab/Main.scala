package backuplab

import java.nio.file.Paths

object Main {
  def main(args: Array[String]): Unit = {
    val application = program
    application.unsafeRun()
  }

  private def program: IO[Unit] = {
    val configPath = Paths.get("config.properties")
    ConfigService.loadOrCreate(configPath).flatMap {
      case Left(error) => IO.delay(println(ErrorMessages.text(error)))
      case Right(config) =>
        val log = new LogService(Paths.get(config.logFile))
        val console = new ConsoleApp(configPath, config, log)
        for {
          _ <- log.info("Конфигурация загружена")
          _ <- console.run()
        } yield ()
    }
  }
}
