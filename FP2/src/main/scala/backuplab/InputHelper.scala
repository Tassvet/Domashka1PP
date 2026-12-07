package backuplab

import scala.annotation.tailrec
import scala.io.StdIn

object InputHelper {
  def read(prompt: String): IOResult[String] = {
    IOResult.delay(readNow(prompt))
  }

  // вызовы этого метода находятся внутри отложенных действий IOResult
  private def readNow(prompt: String): Either[AppError, String] = {
    print(prompt)
    val line = FileHelper.attempt("чтение ввода", "консоль") {
      Option(StdIn.readLine())
    }

    line.flatMap {
      case Some(text) => Right(text.trim)
      case None => Left(AppError.InputClosed)
    }
  }

  def readWithDefault(prompt: String, default: String): IOResult[String] = {
    val question = s"$prompt [$default]: "
    read(question).map { answer =>
      if (answer.isEmpty) default else answer
    }
  }

  def readYesNo(prompt: String, default: Boolean): IOResult[Boolean] = {
    val defaultText = if (default) "да" else "нет"
    val question = s"$prompt [$defaultText]: "
    IOResult.delay(readYesNoNow(question, default))
  }

  @tailrec
  private def readYesNoNow(question: String, default: Boolean): Either[AppError, Boolean] = {
    readNow(question) match {
      case Left(error) => Left(error)
      case Right(answer) =>
        answer.toLowerCase match {
          case "" => Right(default)
          case "да" | "д" | "yes" | "y" => Right(true)
          case "нет" | "н" | "no" | "n" => Right(false)
          case _ =>
            println("Введите да или нет.")
            readYesNoNow(question, default)
        }
    }
  }

  def readInt(prompt: String, minimum: Int, maximum: Int): IOResult[Int] = {
    IOResult.delay(readIntNow(prompt, minimum, maximum))
  }

  @tailrec
  private def readIntNow(prompt: String, minimum: Int, maximum: Int): Either[AppError, Int] = {
    readNow(prompt) match {
      case Left(error) => Left(error)
      case Right(text) =>
        text.toIntOption match {
          case Some(number) if number >= minimum && number <= maximum => Right(number)
          case _ =>
            println(s"Введите число от $minimum до $maximum.")
            readIntNow(prompt, minimum, maximum)
        }
    }
  }

  def formatBytes(bytes: Long): String = {
    val kilobyte = 1024L
    val megabyte = kilobyte * 1024
    val gigabyte = megabyte * 1024

    if (bytes < kilobyte) s"$bytes байт"
    else if (bytes < megabyte) f"${bytes.toDouble / kilobyte}%.1f КБ"
    else if (bytes < gigabyte) f"${bytes.toDouble / megabyte}%.1f МБ"
    else f"${bytes.toDouble / gigabyte}%.1f ГБ"
  }
}
