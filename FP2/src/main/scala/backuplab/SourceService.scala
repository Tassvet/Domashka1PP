package backuplab

import java.nio.file.attribute.BasicFileAttributes
import java.io.IOException
import java.nio.file.{FileVisitOption, FileVisitResult, Files, Path, Paths, SimpleFileVisitor}
import java.util.Collections
import scala.jdk.CollectionConverters.*
import scala.collection.mutable.ListBuffer

object SourceService {
  def addSource(session: StorageSession, pathText: String, includeSubdirectories: Boolean,
      exclusions: List[String]): IO[Either[AppError, BackupSource]] =
    IO.delay(addSourceNow(session, pathText, includeSubdirectories, exclusions))

  private def addSourceNow(session: StorageSession, pathText: String, includeSubdirectories: Boolean,
      exclusions: List[String]): Either[AppError, BackupSource] = {
    for {
      path <- checkedPath(session, pathText, None)
      _ <- validateExclusions(exclusions)
      source = BackupSource(
        id = session.data.nextSourceId,
        path = path.toString,
        includeSubdirectories = includeSubdirectories,
        exclusions = exclusions,
        enabled = true,
        lastSuccessfulBackup = None
      )
      newSources = session.data.sources :+ source
      newData = session.data.copy(sources = newSources, nextSourceId = source.id + 1)
      _ <- saveChange(session, newData)
    } yield source
  }

  def editSource(session: StorageSession, id: Int, pathText: String, include: Boolean,
      exclusions: List[String]): IO[Either[AppError, Unit]] =
    IO.delay(editSourceNow(session, id, pathText, include, exclusions))

  private def editSourceNow(session: StorageSession, id: Int, pathText: String, include: Boolean,
      exclusions: List[String]): Either[AppError, Unit] = {
    for {
      old <- findSource(session, id)
      path <- checkedPath(session, pathText, Some(id))
      _ <- validateExclusions(exclusions)
      changed = old.copy(
        path = path.toString,
        includeSubdirectories = include,
        exclusions = exclusions
      )
      _ <- replaceSource(session, changed)
    } yield ()
  }

  def findSource(session: StorageSession, id: Int): Either[AppError, BackupSource] = {
    val source = session.data.sources.find(item => item.id == id)
    source.toRight(AppError.SourceNotFound(id))
  }

  def removeSource(session: StorageSession, id: Int): IO[Either[AppError, Unit]] =
    IO.delay(removeSourceNow(session, id))

  private def removeSourceNow(session: StorageSession, id: Int): Either[AppError, Unit] = {
    findSource(session, id).flatMap { _ =>
      val remaining = session.data.sources.filterNot(source => source.id == id)
      val newData = session.data.copy(sources = remaining)
      saveChange(session, newData)
    }
  }

  def toggleSource(session: StorageSession, id: Int): IO[Either[AppError, Boolean]] =
    IO.delay(toggleSourceNow(session, id))

  private def toggleSourceNow(session: StorageSession, id: Int): Either[AppError, Boolean] = {
    findSource(session, id).flatMap { source =>
      val enabled = !source.enabled
      val sources = session.data.sources.map { current =>
        if (current.id == id) current.copy(enabled = enabled) else current
      }
      val newData = session.data.copy(sources = sources)
      saveChange(session, newData).map(_ => enabled)
    }
  }

  def state(source: BackupSource): IO[SourceState] =
    IO.delay(stateNow(source))

  private def stateNow(source: BackupSource): SourceState = {
    if (!source.enabled) SourceState.Disabled
    else if (Files.isReadable(Paths.get(source.path))) SourceState.Enabled
    else SourceState.Unavailable
  }

  // вызывается при запуске ScanService.scan
  private[backuplab] def collectFilesNow(source: BackupSource): Either[AppError, CollectedFiles] = {
    val root = Paths.get(source.path)
    if (!Files.exists(root) || !Files.isReadable(root)) {
      Left(AppError.SourceUnavailable(source.path))
    } else if (Files.isRegularFile(root)) {
      Right(CollectedFiles(List(root), Nil))
    } else if (Files.isDirectory(root)) {
      collectDirectory(root, source)
    } else {
      Left(AppError.SourceUnavailable(source.path))
    }
  }

  private def collectDirectory(root: Path, source: BackupSource): Either[AppError, CollectedFiles] = {
    val files = ListBuffer.empty[Path]
    val problems = ListBuffer.empty[AppError]
    val depth = if (source.includeSubdirectories) Int.MaxValue else 1

    // Java вызывает методы этого объекта при обходе папки
    val visitor = new SimpleFileVisitor[Path]() {
      override def preVisitDirectory(directory: Path, attributes: BasicFileAttributes): FileVisitResult = {
        val relativePath = root.relativize(directory)
        val skipDirectory = directory != root && isExcluded(relativePath, source.exclusions)
        if (skipDirectory) FileVisitResult.SKIP_SUBTREE
        else FileVisitResult.CONTINUE
      }

      override def visitFile(file: Path, attributes: BasicFileAttributes): FileVisitResult = {
        val relativePath = root.relativize(file)
        if (attributes.isRegularFile && !isExcluded(relativePath, source.exclusions)) {
          files += file
        }
        FileVisitResult.CONTINUE
      }

      override def visitFileFailed(file: Path, error: IOException): FileVisitResult = {
        problems += AppError.FileUnavailable(file.toString)
        FileVisitResult.CONTINUE
      }
    }

    FileHelper.attempt("обход источника", source.path) {
      val options = Collections.emptySet[FileVisitOption]()
      Files.walkFileTree(root, options, depth, visitor)
      CollectedFiles(files.toList, problems.toList)
    }
  }

  private[backuplab] def relativePathNow(source: BackupSource, file: Path): String = {
    val root = Paths.get(source.path)
    val relativePath = if (Files.isRegularFile(root)) root.getFileName else root.relativize(file)
    relativePath.toString.replace('\\', '/')
  }

  // исключённый настройками файл не считается удалённым с диска
  def isTracked(source: BackupSource, relative: String): Boolean = {
    val path = Paths.get(relative)
    val allowedDepth = source.includeSubdirectories || path.getNameCount == 1
    val excluded = isExcluded(path, source.exclusions)
    allowedDepth && !excluded
  }

  def validateExclusions(rules: List[String]): Either[AppError, Unit] = {
    val unsupported = "[]{}"
    val invalidRule = rules.find(rule => rule.exists(symbol => unsupported.contains(symbol)))
    invalidRule match {
      case Some(rule) => Left(AppError.InvalidSetting("исключения", rule))
      case None => Right(())
    }
  }

  private def checkedPath(session: StorageSession, text: String, currentId: Option[Int]): Either[AppError, Path] = {
    FileHelper.path(text).flatMap { path =>
      val validSource = Files.isRegularFile(path) || Files.isDirectory(path)
      if (!validSource) Left(AppError.SourceUnavailable(text))
      else {
        val duplicate = session.data.sources.exists { source =>
          val otherSource = !currentId.contains(source.id)
          otherSource && Paths.get(source.path) == path
        }
        if (duplicate) Left(AppError.DuplicateSource(text)) else Right(path)
      }
    }
  }

  private def isExcluded(path: Path, rules: List[String]): Boolean = {
    val segments = path.iterator().asScala.map(segment => segment.toString.toLowerCase).toList
    val fullPath = path.toString.replace('\\', '/').toLowerCase
    rules.exists { rule =>
      val regex = globToRegex(rule.toLowerCase)
      val matchesSegment = segments.exists(segment => segment.matches(regex))
      matchesSegment || fullPath.matches(regex)
    }
  }

  private def globToRegex(rule: String): String = {
    val patternParts = rule.map {
      case '*' => ".*"
      case '?' => "."
      case c if "\\.^$|()[]{}+".contains(c) => "\\" + c
      case c => c.toString
    }
    "^" + patternParts.mkString + "$"
  }

  private def replaceSource(session: StorageSession, updated: BackupSource): Either[AppError, Unit] = {
    val sources = session.data.sources.map { current =>
      if (current.id == updated.id) updated else current
    }
    val newData = session.data.copy(sources = sources)
    saveChange(session, newData)
  }

  private def saveChange(session: StorageSession, data: StorageData): Either[AppError, Unit] = {
    val previousData = session.data
    session.data = data
    ContainerService.saveNow(session) match {
      case Right(_) => Right(())
      case Left(error) =>
        session.data = previousData
        Left(error)
    }
  }
}
