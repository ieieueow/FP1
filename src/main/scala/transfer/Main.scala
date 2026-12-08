package transfer

import java.io.File
import scala.io.StdIn

object Main {
  private val emptySession = Session(None, None, Nil, Nil, Nil, None, None)

  def main(args: Array[String]): Unit = {
    println("Transfer Manager")
    println("Введите help для списка команд")
    println()

    val configPath = if (args.length > 0) args(0) else "config.txt"
    val config = loadConfig(configPath)

    Logger.init(config.logFile)
    Logger.log("Запуск приложения")

    var session = emptySession
    var curConfig = config
    var running = true

    while (running) {
      print("> ")
      val line = StdIn.readLine()

      if (line == null) {
        running = false
      } else {
        val trimmed = line.trim
        if (trimmed.nonEmpty) {
          Command.parseCommand(trimmed) match {
            case None =>
              println("Неизвестная команда или неверные аргументы. Введите help.")
              Logger.log("Не разобрана команда: " + trimmed)

            case Some(cmd) =>
              handle(cmd, session, curConfig, configPath) match {
                case Some((s, c)) => session = s; curConfig = c
                case None         => running = false
              }
          }
        }
      }
    }

    Logger.log("Завершение приложения")
  }
  
  private def loadConfig(path: String): Config = {
    val loaded: Either[AppError, Config] =
      Config.load(path)
        .left.map(e => AppError.ConfigUnavailable(e.message))
        .flatMap { cfg =>
          Config.validate(cfg).left.map(e => AppError.ConfigUnavailable(e.message))
        }

    loaded match {
      case Left(err) =>
        println(err.message)
        println("Будут использованы значения по умолчанию")
        Config.defaults

      case Right(cfg) =>
        println("Конфигурация загружена: " + path)
        cfg
    }
  }

  private def handle(cmd: Command, session: Session, config: Config,
                     configPath: String): Option[(Session, Config)] = {

    def ok(s: Session = session): Option[(Session, Config)] = Some((s, config))

    cmd match {
      case Command.Help =>
        printHelp()
        ok()

      case Command.Exit =>
        println("Завершение работы")
        None

      case Command.CreateSet(name) =>
        println("Создан набор: " + name)
        Logger.log("Создан набор " + name)
        ok(session.copy(setName = Some(name), sources = Nil, emptyDirs = Nil,
          media = Nil, plan = None, lastManifest = None))

      case Command.DeleteSet =>
        if (session.setName.isEmpty) {
          println(OpError.NoSet.message)
          ok()
        } else {
          println("Набор удалён")
          Logger.log("Удалён текущий набор")
          ok(emptySession)
        }

      case Command.AddFile(path) =>
        val result: Either[OpError, List[SourceFile]] =
          if (session.setName.isEmpty) Left(OpError.NoSet)
          else Sources.addFile(path, session.sources)

        result match {
          case Left(err) =>
            println("Ошибка: " + err.message)
            ok()
          case Right(files) =>
            println("Добавлен файл: " + new File(path).getName)
            Logger.log("Добавлен файл " + path)
            ok(session.copy(sources = files, plan = None))
        }

      case Command.AddDirectory(path) =>
        val result: Either[OpError, List[SourceFile]] =
          if (session.setName.isEmpty) Left(OpError.NoSet)
          else Sources.addDirectory(path, session.sources)

        result match {
          case Left(err) =>
            println("Ошибка: " + err.message)
            ok()
          case Right(files) =>
            val added = files.size - session.sources.size
            val empty = Sources.emptyDirs(new File(path))
            println("Добавлен каталог: " + path + ", файлов внутри: " + added +
              ", пустых каталогов: " + empty.size)
            Logger.log("Добавлен каталог " + path + ", файлов: " + added)
            ok(session.copy(sources = files, emptyDirs = session.emptyDirs ++ empty, plan = None))
        }

      case Command.RemoveSource(path) =>
        val filtered = session.sources.filterNot(_.relativePath == path)
        if (filtered.size == session.sources.size) {
          println(OpError.SourceNotFound(path).message)
          ok()
        } else {
          println("Исключён из набора: " + path)
          Logger.log("Исключён исходный объект " + path)
          ok(session.copy(sources = filtered, plan = None))
        }

      case Command.ShowSources =>
        if (session.sources.isEmpty) println("Набор пуст")
        else println(describeSources(session.sources))
        ok()

      case Command.AddMedia(path) =>
        val entered = Utils.prompt("  Название носителя")
        val nameOpt = Option(entered).filter(_.nonEmpty)

        addMedia(session, path, nameOpt, config) match {
          case Left(err) =>
            println("Ошибка: " + err.message)
            ok()
          case Right((newSession, media)) =>
            println("Носитель " + media.number + ": " + media.name)
            println("  Доступно физически: " + Utils.formatSize(media.totalSpace))
            println("  Резерв: " + Utils.formatSize(media.reservedSpace))
            println("  Разрешено использовать: " + Utils.formatSize(media.availableSpace))
            Logger.log("Добавлен носитель " + media.name + ": " + media.path)
            ok(newSession)
        }

      case Command.LimitMedia(number, limit) =>
        findMedia(session, number) match {
          case None =>
            println(OpError.MediaNotFound(number).message)
            ok()
          case Some(_) =>
            val updated = session.media.map(m =>
              if (m.number == number) m.copy(limitSpace = limit) else m)
            println("Для носителя " + number + " задан лимит: " + Utils.formatSize(limit))
            ok(session.copy(media = updated, plan = None))
        }

      case Command.RemoveMedia(number) =>
        if (session.media.isEmpty) {
          println(OpError.NoMedia.message)
          ok()
        } else {
          findMedia(session, number) match {
            case None =>
              println(OpError.MediaNotFound(number).message)
              ok()
            case Some(_) =>
              val renumbered = session.media.filterNot(_.number == number)
                .zipWithIndex.map { case (m, i) => m.copy(number = i + 1) }
              println("Носитель " + number + " удалён из списка")
              ok(session.copy(media = renumbered, plan = None))
          }
        }

      case Command.ShowMedia =>
        println(describeMedia(session.media))
        ok()

      case Command.MakePlan =>
        handlePlan(session, config)

      case Command.Write =>
        session.plan.fold {
          println("Сначала постройте план: plan")
          ok()
        } { plan =>
          val missing = session.sources.count(sf => !new File(sf.absolutePath).exists())

          if (missing > 0) {
            println("Исходные файлы изменились: недоступно " + missing +
              ". Перестройте план командой plan")
            ok(session.copy(plan = None))
          } else if (!Utils.askYesNo("Начать запись")) {
            println("Запись отменена")
            ok()
          } else {
            Writer.write(plan, session.sources, session.emptyDirs, config) match {
              case Left(err) =>
                println()
                println(err)
                ok()
              case Right(_) =>
                val path = plan.mediaList.headOption
                  .map(_.path + "/" + config.manifestFile)
                  .getOrElse(config.workDirectory + "/" + config.manifestFile)
                ok(session.copy(lastManifest = Some(path)))
            }
          }
        }

      case Command.Resume =>
        val statePath = config.workDirectory + "/state.txt"

        ManifestIO.load(statePath) match {
          case Left(err) =>
            println("Нет сохранённого состояния: " + err.message)
            ok()

          case Right(state) =>
            if (state.completed) {
              println("Набор уже завершён")
            } else {
              println()
              println("Обнаружена незавершённая операция:")
              println("  Набор: " + state.name)
              println("  Завершено частей: " + state.partsWritten + " из " + state.parts.size)

              if (Utils.askYesNo("Продолжить запись")) {
                Writer.resume(state, config) match {
                  case Left(err) =>
                    println()
                    println(err)
                  case Right(m) =>
                    println()
                    println("Запись завершена: " + m.partsWritten + " частей")
                }
              }
            }
            ok()
        }

      case Command.Verify(pathOpt) =>
        val path = pathOpt.getOrElse(Utils.prompt("  Путь к манифесту"))

        if (path.isEmpty) {
          println("Использование: verify [манифест]")
        } else {
          ManifestIO.load(path) match {
            case Left(err) =>
              println("Ошибка: " + err.message)
            case Right(manifest) =>
              Verifier.run(manifest, config) match {
                case Left(err) =>
                  println()
                  println(err)
                case Right(_) =>
                  println()
                  println("Проверка набора пройдена успешно")
              }
          }
        }
        ok()

      case Command.Restore(outputOpt) =>
        val manifestPath = Utils.prompt("  Путь к манифесту")
        val output = outputOpt.getOrElse(Utils.prompt("  Каталог восстановления"))

        if (manifestPath.isEmpty || output.isEmpty) {
          println("Использование: restore [каталог]")
        } else {
          ManifestIO.load(manifestPath) match {
            case Left(err) =>
              println("Ошибка: " + err.message)
            case Right(manifest) =>
              Restorer.run(manifest, output, config) match {
                case Left(err) =>
                  println()
                  println(err)
                case Right(msg) =>
                  println()
                  println(msg)
              }
          }
        }
        ok()

      case Command.ShowManifest(path) =>
        ManifestIO.load(path) match {
          case Left(err) => println("Ошибка: " + err.message)
          case Right(m)  => println(describeManifest(m))
        }
        ok()

      case Command.Reload =>
        val loaded = Config.load(configPath)
          .left.map(_.message)
          .flatMap(cfg => Config.validate(cfg).left.map(_.message))

        loaded match {
          case Left(msg) =>
            println("Не удалось перезагрузить конфигурацию: " + msg)
            ok()
          case Right(cfg) =>
            Logger.init(cfg.logFile)
            Logger.log("Конфигурация перезагружена")
            println("Конфигурация перезагружена из " + configPath)
            Some((session, cfg))
        }
    }
  }

  private def handlePlan(session: Session, config: Config): Option[(Session, Config)] = {
    session.setName match {
      case None =>
        println(OpError.NoSet.message)
        Some((session, config))

      case Some(name) =>
        if (session.media.isEmpty) {
          println("Добавьте хотя бы один носитель: add-media <путь>")
          Some((session, config))
        } else {
          val unreadable = Sources.unreadable(session.sources)
          val conflicts = Sources.pathConflicts(session.sources)

          if (conflicts.nonEmpty) {
            println(describeProblems(unreadable, conflicts))
            println()
            println("Конфликты путей нужно устранить вручную: remove-source <путь>")
            Some((session, config))
          } else if (unreadable.nonEmpty) {
            println(describeProblems(unreadable, conflicts))

            askResolve() match {
              case "1" =>
                val paths = unreadable.map(_.relativePath).toSet
                val filtered = session.sources.filterNot(sf => paths.contains(sf.relativePath))
                println("Исключено файлов: " + unreadable.size)
                Some((session.copy(sources = filtered, plan = None), config))

              case "2" =>
                println("Повторите команду plan после устранения проблем")
                Some((session, config))

              case _ =>
                println("Формирование набора отменено")
                Some((session.copy(sources = Nil, plan = None), config))
            }
          } else {
            Planner.build(name, session.sources, session.media, config) match {
              case Left(err) =>
                println()
                println(err.message)
                Some((session, config))

              case Right(plan) =>
                println(Planner.describe(plan))
                println()
                println("Частей: " + plan.parts.size + ", суммарный объём: " +
                  Utils.formatSize(plan.totalSize))
                println("Для записи введите write")
                Logger.log("Построен план набора " + name + ": частей " + plan.parts.size)
                Some((session.copy(plan = Some(plan)), config))
            }
          }
        }
    }
  }

  private def findMedia(session: Session, number: Int): Option[Media] =
    session.media.find(_.number == number)

  private def addMedia(session: Session, path: String, nameOpt: Option[String],
                       config: Config): Either[OpError, (Session, Media)] = {
    val dir = new File(path)

    if (!dir.isDirectory) Left(OpError.Invalid("Каталог недоступен: " + path))
    else if (!dir.canWrite) Left(OpError.Invalid("Носитель защищён от записи: " + path))
    else {
      val num = session.media.size + 1
      val name = nameOpt.getOrElse("MEDIA-" + num)
      val media = Media(num, name, dir.getAbsolutePath, dir.getUsableSpace,
        config.reservedSpacePerMedia, Long.MaxValue)

      Right((session.copy(media = session.media :+ media, plan = None), media))
    }
  }

  private def describeSources(files: List[SourceFile]): String = {
    val total = files.map(_.size).sum
    val sorted = files.sortBy(_.relativePath)

    val shown = sorted.take(20)
      .map(sf => "   " + sf.relativePath + "   " + Utils.formatSize(sf.size))
      .mkString("\n")

    val rest = if (sorted.size > 20) "\n  ... и ещё " + (sorted.size - 20) else ""

    "Набор: всего файлов " + files.size + "\n" +
      "Общий объём: " + Utils.formatSize(total) + "\n\n" + shown + rest + "\n"
  }

  private def describeProblems(unreadable: List[SourceFile], conflicts: List[String]): String = {
    val unreadablePart =
      if (unreadable.isEmpty) ""
      else "\nНедоступно для чтения: " + unreadable.size + "\n" +
        unreadable.take(10).map(sf => "   " + sf.relativePath).mkString("\n")

    val conflictsPart =
      if (conflicts.isEmpty) ""
      else "\nКонфликтов путей: " + conflicts.size + "\n" +
        conflicts.take(10).map(p => "   " + p).mkString("\n")

    "\nОбнаружены проблемы перед построением плана:\n" + unreadablePart + conflictsPart
  }

  private def describeMedia(media: List[Media]): String = {
    if (media.isEmpty) "Носители не добавлены"
    else media.map { m =>
      m.number + ". " + m.name + "\n" +
        "   Путь: " + m.path + "\n" +
        "   Доступно: " + Utils.formatSize(m.availableSpace)
    }.mkString("\nНосители:\n\n", "\n", "")
  }

  private def describeManifest(m: Manifest): String = {
    val total = m.sourceFiles.map(_.size).sum

    val parts = m.parts.sortBy(_.number)
      .map(p => "   " + p.fileName + "  носитель " + p.mediaNumber + "   " + Utils.formatSize(p.size))
      .mkString("\n")

    "\nНабор: " + m.name + "\n" +
      "Идентификатор: " + m.setId + "\n" +
      "Создан: " + m.createdAt + "\n" +
      "Носителей: " + m.mediaCount + " (" + m.mediaNames.mkString(", ") + ")\n" +
      "Частей: " + m.parts.size + ", записано: " + m.partsWritten + "\n" +
      "Исходных файлов: " + m.sourceFiles.size + "\n" +
      "Исходный объём: " + Utils.formatSize(total) + "\n" +
      "Завершён: " + (if (m.completed) "да" else "нет") + "\n" +
      "\nРаспределение частей:\n" + parts + "\n"
  }

  private def askResolve(): String = {
    println()
    println("Выберите действие:")
    println("  1 - исключить недоступные файлы из набора")
    println("  2 - повторить проверку")
    println("  3 - отменить формирование набора")
    Utils.prompt("  Действие")
  }

  private def printHelp(): Unit = {
    println()
    println("Команды:")
    println("  create-set <имя>             создать новый переносимый набор")
    println("  delete-set                   удалить текущий набор")
    println("  add-file <путь>              добавить отдельный файл")
    println("  add-directory <путь>         добавить каталог со всем содержимым")
    println("  remove-source <путь>         исключить объект из набора")
    println("  sources                      показать состав набора")
    println("  add-media <путь>             добавить носитель")
    println("  limit-media <номер> <объём>  ограничить используемый объём носителя")
    println("  remove-media <номер>         удалить носитель из списка")
    println("  media                        показать носители")
    println("  plan                         построить план распределения")
    println("  write                        начать запись")
    println("  resume                       продолжить прерванную запись")
    println("  verify [манифест]            проверить готовый набор")
    println("  restore [каталог]            восстановить файлы")
    println("  manifest <путь>              показать информацию из манифеста")
    println("  reload                       перезагрузить конфигурацию")
    println("  exit                         завершить работу")
  }
}