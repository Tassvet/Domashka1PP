package backuplab

import java.nio.file.{FileSystems, Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success}
import IOResult.{effect, fromEither, pure}

// только этот класс и InputHelper ведут диалог с пользователем
class ConsoleApp(configPath: Path, initialConfig: AppConfig, log: LogService) {
  private var config = initialConfig
  private var currentStorage: Option[StorageSession] = None
  def run(): IO[Unit] = {
    val program = for {
      _ <- IO.delay {
        println("Переносное резервное хранилище — ФП2")
        println("Введите help для просмотра команд.")
      }
      _ <- log.info("Приложение запущено")
      _ <- commandLoop()
    } yield ()

    val finish = for {
      _ <- closeCurrentStorage()
      _ <- log.info("Приложение завершено")
      _ <- IO.delay(println("Работа завершена."))
    } yield ()

    program.guarantee(finish)
  }

  private def commandLoop(): IO[Unit] = {
    for {
      result <- readAndExecute()
      keepGoing <- handleCommandResult(result)
      _ <- showLogError()
      _ <- if (keepGoing) commandLoop() else IO.pure(())
    } yield ()
  }

  private def readAndExecute(): IO[Either[AppError, Boolean]] = {
    val command = for {
      input <- InputHelper.read("\n> ")
      parsed <- fromEither(Command.parse(input))
      keepGoing <- execute(parsed)
    } yield keepGoing

    command.run.attempt.map {
      case Success(result) => result
      case Failure(error) =>
        val reason = error.getClass.getSimpleName
        Left(AppError.IoFailure("выполнение команды", "приложение", reason))
    }
  }

  private def handleCommandResult(result: Either[AppError, Boolean]): IO[Boolean] = {
    result match {
      case Right(keepGoing) => IO.pure(keepGoing)
      case Left(AppError.InputClosed) => IO.pure(false)
      case Left(error) =>
        for {
          _ <- IO.delay(println(ErrorMessages.text(error)))
          _ <- log.warning("Команда не выполнена")
        } yield true
    }
  }

  private def showLogError(): IO[Unit] = {
    log.takeLastError().map { error =>
      error.foreach(problem => println(ErrorMessages.text(problem)))
    }
  }

  private def execute(command: Command): IOResult[Boolean] = {
    val action = command match {
      case Command.Create => createStorage()
      case Command.Open => openStorage()
      case Command.Info => withStorage(session => display(showInfo(session)))
      case Command.Sources => withStorage(manageSources)
      case Command.Scan => withStorage(scanStorage)
      case Command.Backup => withStorage(createBackup)
      case Command.Versions => withStorage(session => display(showVersions(session)))
      case Command.Restore => withStorage(restoreFiles)
      case Command.Verify => withStorage(verifyStorage)
      case Command.Reload => reloadConfig()
      case Command.Help => display(showHelp())
      case Command.Exit | Command.Empty => pure(())
    }
    action.map(_ => command != Command.Exit)
  }

  // вывод откладывается до выполнения соответствующего шага диалога
  private def display(action: => Unit): IOResult[Unit] =
    effect(IO.delay(action))

  private def showHelp(): Unit = println(
    """create   — создать хранилище
      |open     — открыть хранилище
      |info     — сведения о хранилище
      |sources  — настройка источников
      |scan     — поиск изменений
      |backup   — сохранить изменения
      |versions — список версий
      |restore  — восстановить версию
      |verify   — проверить целостность
      |reload   — перечитать config.properties
      |help     — список команд
      |exit     — выход""".stripMargin)

  private case class KeyChoice(key: Option[Array[Byte]], saveToFile: Boolean)

  private def createStorage(): IOResult[Unit] = {
    for {
      directory <- chooseDirectory(allowCreate = true)
      name <- InputHelper.readWithDefault("Имя файла хранилища", config.defaultContainerName)
      _ <- fromEither(validateFileName(name))
      path = directory.resolve(name)
      exists <- effect(IO.delay(Files.exists(path)))
      _ <- if (exists) confirm("Файл уже существует. Перезаписать?", false) else pure(())
      title <- InputHelper.readWithDefault("Название хранилища", "Моя резервная копия")
      encrypted <- InputHelper.readYesNo("Использовать шифрование?", false)
      choice <- chooseKey(encrypted)
      session <- IOResult(ContainerService.create(path, title, encrypted, choice.key, config.hashAlgorithm))
      _ <- effect(replaceCurrentStorage(session))
      _ <- display(println(s"Хранилище создано: $path"))
      _ <- effect(log.info(s"Создано хранилище: $path"))
      _ <- if (choice.saveToFile) saveKey(path, choice.key) else pure(())
      _ <- addInitialSources(session)
    } yield ()
  }

  private def chooseKey(encrypted: Boolean): IOResult[KeyChoice] = {
    if (!encrypted) pure(KeyChoice(None, false))
    else {
      for {
        key <- effect(CryptoService.generateKey())
        _ <- display {
          println("1. Сохранить ключ в каталоге из конфигурации")
          println("2. Показать ключ и не сохранять его")
        }
        mode <- InputHelper.readInt("Способ хранения ключа: ", 1, 2)
        _ <- if (mode == 1) pure(()) else showKeyAndConfirm(key)
      } yield KeyChoice(Some(key), mode == 1)
    }
  }

  private def showKeyAndConfirm(key: Array[Byte]): IOResult[Unit] = {
    display {
      println("Ключ доступа:")
      println(CryptoService.keyToText(key))
      println("Без ключа открыть хранилище будет невозможно.")
    }.flatMap(_ => confirm("Подтвердите, что сохранили ключ", false))
  }

  private def saveKey(path: Path, key: Option[Array[Byte]]): IOResult[Unit] = key match {
    case None => pure(())
    case Some(value) => effect(KeyService.saveKey(config, path, value).map {
      case Right(savedPath) =>
        println(s"Ключ сохранён: $savedPath")
        println("Сохраните отдельную копию ключа в надёжном месте.")
      case Left(error) =>
        println(ErrorMessages.text(error))
        println("Сохраните ключ самостоятельно:")
        println(CryptoService.keyToText(value))
    })
  }

  private def addInitialSources(session: StorageSession): IOResult[Unit] = {
    InputHelper.readYesNo("Добавить источник резервного копирования?", false).flatMap {
      case true => addSource(session).flatMap(_ => addInitialSources(session))
      case false => pure(())
    }
  }

  private def openStorage(): IOResult[Unit] = {
    for {
      directory <- chooseDirectory(allowCreate = false)
      containers <- listContainers(directory)
      _ <- display {
        for ((path, index) <- containers.zipWithIndex) {
          val number = index + 1
          println(s"$number. ${path.getFileName}")
        }
      }
      answer <- InputHelper.read("Номер файла или его имя: ")
      path <- fromEither(selectedContainer(answer, directory, containers))
      encrypted <- IOResult(ContainerService.isEncrypted(path))
      key <- if (encrypted) readKey(path).map(Some(_)) else pure(None)
      session <- IOResult(ContainerService.open(path, key))
      _ <- effect(replaceCurrentStorage(session))
      _ <- display(showInfo(session))
      _ <- effect(log.info(s"Открыто хранилище: $path"))
      _ <- if (config.checkOnStorageOpen) scanStorage(session) else pure(())
    } yield ()
  }

  private def selectedContainer(
      answer: String,
      directory: Path,
      containers: List[Path]
  ): Either[AppError, Path] = {
    if (answer.isEmpty) Left(AppError.InvalidPath(answer))
    else {
      answer.toIntOption match {
        case Some(number) if number >= 1 && number <= containers.size =>
          Right(containers(number - 1))
        case _ =>
          val namedPath = directory.resolve(answer)
          FileHelper.path(namedPath.toString)
      }
    }
  }

  private def readKey(path: Path): IOResult[Array[Byte]] = {
    val defaultPath = KeyService.defaultKeyPath(config, path)
    for {
      _ <- display(println("Хранилище зашифровано."))
      exists <- effect(IO.delay(Files.isRegularFile(defaultPath)))
      key <- if (exists) chooseKeyInput(defaultPath) else readKeyFromKeyboard()
    } yield key
  }

  private def chooseKeyInput(defaultPath: Path): IOResult[Array[Byte]] = {
    for {
      _ <- display {
        println(s"1. Использовать файл ключа: $defaultPath")
        println("2. Ввести ключ вручную")
      }
      mode <- InputHelper.readInt("Выберите способ: ", 1, 2)
      key <- if (mode == 1) IOResult(KeyService.loadKey(defaultPath)) else readKeyFromKeyboard()
    } yield key
  }

  private def readKeyFromKeyboard(): IOResult[Array[Byte]] =
    InputHelper.read("Ключ доступа: ").flatMap(text => fromEither(CryptoService.textToKey(text)))

  private def showInfo(session: StorageSession): Unit = {
    println(s"Хранилище: ${session.data.name}")
    println(s"Файл: ${session.containerPath}")
    println(s"Шифрование: ${yesNo(session.encrypted)}")
    println(s"Источников: ${session.data.sources.size}")
    println(s"Версий: ${session.data.versions.size}")
    val latestVersion = session.data.versions.sortBy(version => version.id).lastOption
    val latestDate = latestVersion.map(version => version.createdAt).getOrElse("отсутствует")
    println(s"Последняя копия: $latestDate")
  }

  private def manageSources(session: StorageSession): IOResult[Unit] = {
    val action = for {
      _ <- showSources(session)
      _ <- display(println("Команды: add, edit, remove, toggle, back"))
      input <- InputHelper.read("sources> ")
      command <- fromEither(SourceCommand.parse(input))
      _ <- command match {
        case SourceCommand.Add => addSource(session)
        case SourceCommand.Edit => editSource(session)
        case SourceCommand.Remove => removeSource(session)
        case SourceCommand.Toggle => toggleSource(session)
        case SourceCommand.Back | SourceCommand.Empty => pure(())
      }
    } yield command

    IOResult(action.run.flatMap {
      case Right(SourceCommand.Back) => IO.pure(Right(()))
      case Right(_) => manageSources(session).run
      case Left(AppError.InputClosed) => IO.pure(Left(AppError.InputClosed))
      case Left(error) =>
        IO.delay(println(ErrorMessages.text(error))).flatMap(_ => manageSources(session).run)
    })
  }

  private def showSources(session: StorageSession): IOResult[Unit] = {
    val sources = session.data.sources
    if (sources.isEmpty) display(println("Источники не настроены."))
    else {
      val printEach = IO.traverse(sources) { source =>
        SourceService.state(source).map { state =>
          showSource(source, state)
        }
      }
      effect(printEach.map(_ => ()))
    }
  }

  private def showSource(source: BackupSource, state: SourceState): Unit = {
    val description = state match {
      case SourceState.Enabled => "доступен"
      case SourceState.Disabled => "отключён"
      case SourceState.Unavailable => "недоступен"
    }
    println(s"${source.id}. ${source.path} ($description)")
    println(s"   Вложенные каталоги: ${yesNo(source.includeSubdirectories)}")
    println(s"   Исключения: ${source.exclusions.mkString(", ")}")
    println(s"   Последняя копия: ${source.lastSuccessfulBackup.getOrElse("отсутствует")}")
  }

  private def addSource(session: StorageSession): IOResult[Unit] = {
    for {
      text <- InputHelper.read("Путь к файлу или каталогу: ")
      path <- fromEither(FileHelper.path(text))
      directory <- effect(IO.delay(Files.isDirectory(path)))
      include <- {
        if (directory) InputHelper.readYesNo("Включать вложенные каталоги?", true)
        else pure(false)
      }
      defaultRules = config.defaultExclusions.mkString(",")
      rules <- InputHelper.readWithDefault("Исключения через запятую (- — без исключений)", defaultRules)
      source <- IOResult(SourceService.addSource(session, text, include, parseExclusions(rules)))
      _ <- display(println(s"Источник добавлен под номером ${source.id}."))
      _ <- effect(log.info(s"Добавлен источник: ${source.path}"))
    } yield ()
  }

  private def editSource(session: StorageSession): IOResult[Unit] = {
    for {
      id <- InputHelper.readInt("Номер источника: ", 1, Int.MaxValue)
      source <- fromEither(SourceService.findSource(session, id))
      path <- InputHelper.readWithDefault("Путь", source.path)
      include <- InputHelper.readYesNo("Включать вложенные каталоги?", source.includeSubdirectories)
      defaultRules = source.exclusions.mkString(",")
      rules <- InputHelper.readWithDefault("Исключения (- — без исключений)", defaultRules)
      _ <- IOResult(SourceService.editSource(session, id, path, include, parseExclusions(rules)))
      _ <- display(println("Источник изменён."))
      _ <- effect(log.info(s"Изменён источник $id"))
    } yield ()
  }

  private def removeSource(session: StorageSession): IOResult[Unit] = {
    for {
      id <- InputHelper.readInt("Номер источника: ", 1, Int.MaxValue)
      _ <- fromEither(SourceService.findSource(session, id))
      _ <- confirm("Удалить источник из списка? Сохранённые версии останутся.", false)
      _ <- IOResult(SourceService.removeSource(session, id))
      _ <- display(println("Источник удалён из списка."))
      _ <- effect(log.info(s"Удалён источник $id"))
    } yield ()
  }

  private def toggleSource(session: StorageSession): IOResult[Unit] = {
    for {
      id <- InputHelper.readInt("Номер источника: ", 1, Int.MaxValue)
      enabled <- IOResult(SourceService.toggleSource(session, id))
      _ <- display(println(if (enabled) "Источник включён." else "Источник отключён."))
      _ <- effect(log.info(s"Изменено состояние источника $id"))
    } yield ()
  }

  private def scanStorage(session: StorageSession): IOResult[Unit] = {
    for {
      result <- effect(ScanService.scan(session))
      _ <- display(printScanResult(result))
      changesFound = result.changes.size
      problemsFound = result.problems.size
      _ <- effect(log.info(s"Проверка завершена: изменений $changesFound, проблем $problemsFound"))
    } yield ()
  }

  private def printScanResult(result: ScanResult): Unit = {
    println(s"Новые файлы: ${result.addedCount}")
    println(s"Изменённые файлы: ${result.modifiedCount}")
    println(s"Удалённые файлы: ${result.deletedCount}")
    println(s"Переименованные или перемещённые: ${result.movedCount}")
    println(s"Объём файлов с изменениями: ${InputHelper.formatBytes(result.dataSize)}")
    showProblems(result.problems)
    val sorted = result.changes.sortBy(change => change.relativePath)
    for (change <- sorted) {
      val description = change.changeType match {
        case ChangeType.ADDED => "новый"
        case ChangeType.MODIFIED => "изменён"
        case ChangeType.DELETED => "удалён"
        case ChangeType.MOVED =>
          val previousPath = change.previousRelativePath.getOrElse("неизвестного пути")
          s"перемещён из $previousPath"
      }
      println(s"- [$description] ${change.relativePath}")
    }
  }

  private def createBackup(session: StorageSession): IOResult[Unit] = {
    for {
      scan <- effect(ScanService.scan(session))
      _ <- display(printScanResult(scan))
      _ <- fromEither(if (scan.changes.isEmpty) Left(AppError.NoChanges) else Right(()))
      _ <- {
        if (config.confirmBeforeBackup) confirm("Добавить эти изменения в хранилище?", false)
        else pure(())
      }
      comment <- InputHelper.read("Комментарий к версии (можно оставить пустым): ")
      _ <- effect(log.info("Начато резервное копирование"))
      versionComment = Option.when(comment.nonEmpty)(comment)
      result <- IOResult(BackupService.createBackup(session, scan, versionComment, config))
      _ <- display(showBackupResult(result))
      _ <- effect(log.info(s"Создана версия ${result.versionId}, проблем ${result.problems.size}"))
    } yield ()
  }

  private def showBackupResult(result: BackupResult): Unit = {
    val changeCounts =
      s"Добавлено: ${result.added}, обновлено: ${result.modified}, " +
      s"удалено: ${result.deleted}, перемещено: ${result.moved}"
    val written = InputHelper.formatBytes(result.writtenBytes)
    println(s"Создана версия ${result.versionId}.")
    println(changeCounts)
    println(s"Пропущено: ${result.skipped}, записано: $written")
    showProblems(result.problems)
  }

  private def showProblems(problems: List[AppError]): Unit = {
    for (error <- problems) {
      println(ErrorMessages.text(error))
    }
  }

  private def showVersions(session: StorageSession): Unit = {
    if (session.data.versions.isEmpty) println("Сохранённых версий нет.")
    val newestFirst = session.data.versions.sortBy(version => version.id).reverse
    for (version <- newestFirst) {
      val status = version.result match {
        case BackupStatus.Complete => "успешно"
        case BackupStatus.Partial => "частично"
      }
      val comment = version.comment.map(text => s" — $text").getOrElse("")
      val counts = s"+${version.added} ~${version.modified} -${version.deleted} >${version.moved}"
      println(s"${version.id}. ${version.createdAt} $counts $status$comment")
    }
  }

  private def restoreFiles(session: StorageSession): IOResult[Unit] = {
    for {
      _ <- display(showVersions(session))
      versionIds = session.data.versions.map(version => version.id)
      latest <- fromEither(versionIds.maxOption.toRight(AppError.NoVersions))
      text <- InputHelper.readWithDefault("Номер версии", latest.toString)
      version <- fromEither(text.toIntOption.toRight(AppError.InvalidNumber(text)))
      destinationText <- InputHelper.read("Каталог назначения: ")
      destination <- fromEither(FileHelper.path(destinationText))
      plan <- IOResult(RestoreService.plan(session, version, destination))
      allowed <- collectOverwriteAnswers(plan.items, Set.empty)
      _ <- effect(log.info(s"Начато восстановление версии $version"))
      result <- IOResult(RestoreService.restore(session, plan, allowed))
      _ <- display {
        println(s"Восстановлено: ${result.restored}, пропущено: ${result.skipped}, ошибок: ${result.failed}")
        showProblems(result.problems)
      }
      _ <- effect(log.info(s"Восстановление завершено: файлов ${result.restored}, ошибок ${result.failed}"))
    } yield ()
  }

  private def collectOverwriteAnswers(
      remaining: List[RestoreItem],
      allowedPaths: Set[Path]
  ): IOResult[Set[Path]] = {
    remaining match {
      case Nil => pure(allowedPaths)
      case item :: rest =>
        allowOverwrite(item.target).flatMap { overwrite =>
          val updatedPaths = if (overwrite) allowedPaths + item.target else allowedPaths
          collectOverwriteAnswers(rest, updatedPaths)
        }
    }
  }

  private def allowOverwrite(target: Path): IOResult[Boolean] = {
    if (!config.confirmBeforeRestoreOverwrite) pure(config.overwriteExistingWithoutConfirmation)
    else {
      effect(IO.delay(Files.exists(target))).flatMap { exists =>
        if (exists) InputHelper.readYesNo(s"Файл $target уже существует. Перезаписать?", false)
        else pure(false)
      }
    }
  }

  private def verifyStorage(session: StorageSession): IOResult[Unit] = {
    for {
      result <- effect(VerifyService.verify(session))
      _ <- display {
        println(s"Проверено блоков данных: ${result.checked}")
        if (result.problems.isEmpty) println("Хранилище не повреждено.")
        else showProblems(result.problems)
      }
      _ <- effect(log.info(s"Проверка целостности: блоков ${result.checked}, проблем ${result.problems.size}"))
    } yield ()
  }

  private def reloadConfig(): IOResult[Unit] = {
    for {
      loaded <- IOResult(ConfigService.load(configPath))
      _ <- effect(IO.delay { config = loaded })
      _ <- effect(log.updatePath(loaded.logFile))
      _ <- effect(log.info("Конфигурация перезагружена"))
      _ <- display(println("Конфигурация перезагружена."))
    } yield ()
  }

  private def chooseDirectory(allowCreate: Boolean): IOResult[Path] = {
    for {
      roots <- effect(IO.delay {
        val rootDirectories = FileSystems.getDefault.getRootDirectories
        rootDirectories.asScala.toList
      })
      _ <- display {
        println("Доступные устройства:")
        for ((root, index) <- roots.zipWithIndex) {
          val number = index + 1
          println(s"$number. $root")
        }
      }
      answer <- InputHelper.read("Номер устройства или полный путь к каталогу: ")
      directory <- selectedDirectory(answer, roots)
      _ <- prepareDirectory(directory, allowCreate)
    } yield directory
  }

  private def selectedDirectory(answer: String, roots: List[Path]): IOResult[Path] = {
    answer.toIntOption match {
      case Some(number) if number >= 1 && number <= roots.size =>
        val root = roots(number - 1)
        InputHelper.read("Каталог на устройстве (Enter — корень): ").flatMap { folder =>
          val path = root.resolve(folder)
          fromEither(FileHelper.path(path.toString))
        }
      case _ => fromEither(FileHelper.path(answer))
    }
  }

  private def prepareDirectory(directory: Path, allowCreate: Boolean): IOResult[Unit] = {
    for {
      exists <- effect(IO.delay(Files.exists(directory)))
      _ <- if (allowCreate && !exists) {
        confirm("Каталог не существует. Создать?", true).flatMap { _ =>
          IOResult.delay {
            FileHelper.attempt("создание каталога", directory.toString) {
              Files.createDirectories(directory)
              ()
            }
          }
        }
      } else pure(())
      _ <- IOResult.delay {
        if (!Files.isDirectory(directory) || (allowCreate && !Files.isWritable(directory)))
          Left(AppError.DestinationUnavailable(directory.toString))
        else Right(())
      }
    } yield ()
  }

  private def listContainers(directory: Path): IOResult[List[Path]] = IOResult.delay {
    FileHelper.attempt("список контейнеров", directory.toString) {
      val files = Files.list(directory)
      try {
        val regularFiles = files.iterator().asScala.filter(path => Files.isRegularFile(path))
        val containers = regularFiles.filter { path =>
          val fileName = path.getFileName.toString.toLowerCase
          fileName.endsWith(".store")
        }
        containers.toList.sortBy(path => path.getFileName.toString)
      } finally files.close()
    }
  }

  private def validateFileName(name: String): Either[AppError, Unit] = {
    if (name.isEmpty || name == "." || name == ".." || name.exists(c => c == '/' || c == '\\'))
      Left(AppError.InvalidPath(name))
    else Right(())
  }

  private def closeCurrentStorage(): IO[Unit] = {
    IO.delay(currentStorage).flatMap {
      case Some(session) => ContainerService.close(session)
      case None => IO.pure(())
    }
  }

  private def replaceCurrentStorage(session: StorageSession): IO[Unit] =
    closeCurrentStorage().map { _ => currentStorage = Some(session) }

  private def withStorage(action: StorageSession => IOResult[Unit]): IOResult[Unit] =
    IOResult.delay(currentStorage.toRight(AppError.StorageNotOpen)).flatMap(action)

  private def confirm(prompt: String, default: Boolean): IOResult[Unit] =
    InputHelper.readYesNo(prompt, default).flatMap { answer =>
      fromEither(if (answer) Right(()) else Left(AppError.Cancelled))
    }

  private def parseExclusions(text: String): List[String] = {
    if (text == "-") Nil
    else {
      val parts = text.split(",").toList
      val trimmedRules = parts.map(rule => rule.trim)
      trimmedRules.filter(rule => rule.nonEmpty)
    }
  }

  private def yesNo(value: Boolean): String = if (value) "да" else "нет"
}
