package backuplab

import java.nio.file.{Files, Path, Paths}
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Try}

object FileHelper {
  // общий перевод исключения Java в ошибку приложения; вызывается внутри IO
  def attempt[A](operation: String, path: String)(action: => A): Either[AppError, A] = {
    Try(action) match {
      case Success(value) => Right(value)
      case Failure(error) =>
        val reason = error.getClass.getSimpleName
        Left(AppError.IoFailure(operation, path, reason))
    }
  }

  def path(text: String): Either[AppError, Path] = {
    if (text.trim.isEmpty) Left(AppError.InvalidPath(text))
    else {
      val resolved = Try(Paths.get(text).toAbsolutePath.normalize())
      resolved match {
        case Success(value) => Right(value)
        case Failure(_) => Left(AppError.InvalidPath(text))
      }
    }
  }

  private[backuplab] def deleteDirectoryNow(directory: Path): Unit = {
    attempt("удаление рабочей папки", directory.toString) {
      if (Files.exists(directory)) {
        val entries = Files.walk(directory)
        try {
          val paths = entries.iterator().asScala.toList
          val byDepth = paths.sortBy(path => path.getNameCount)
          // сначала удаляем содержимое, потом саму папку
          for (path <- byDepth.reverse) {
            Files.deleteIfExists(path)
          }
        } finally entries.close()
      }
    }
    ()
  }

  // проверяет выход за пределы папки и ссылки на всём пути к файлу
  private[backuplab] def safePath(root: Path, relative: String): Either[AppError, Path] = {
    val resolved = attempt("проверка пути", relative) {
      root.resolve(relative).normalize()
    }
    resolved.flatMap { target =>
      if (!target.startsWith(root) || hasSymbolicLink(target)) Left(AppError.UnsafePath(relative))
      else Right(target)
    }
  }

  @tailrec
  private def hasSymbolicLink(path: Path): Boolean = {
    if (Files.isSymbolicLink(path)) true
    else {
      Option(path.getParent) match {
        case Some(parent) => hasSymbolicLink(parent)
        case None => false
      }
    }
  }
}
