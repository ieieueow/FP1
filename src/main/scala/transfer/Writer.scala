package transfer

import java.io.{BufferedInputStream, BufferedOutputStream, File, FileInputStream, FileOutputStream}
import java.security.MessageDigest
import java.time.LocalDateTime

object Writer {
  private class StreamReader(files: List[SourceFile], skipBytes: Long = 0L) {
    private val sorted = files.sortBy(_.offset)
    private var index = 0
    private var current: BufferedInputStream = null
    private var leftInFile = 0L
    private var toSkip = skipBytes

    def close(): Unit = {
      if (current != null) {
        try current.close() catch { case _: Exception => () }
      }
      current = null
    }

    private def openNext(): Boolean = {
      if (current != null) {
        try current.close() catch { case _: Exception => () }
      }

      if (index >= sorted.length) {
        current = null
        return false
      }

      val sf = sorted(index)
      current = new BufferedInputStream(new FileInputStream(new File(sf.absolutePath)))
      leftInFile = sf.size
      index += 1

      if (toSkip > 0) {
        val skipInThis = math.min(toSkip, leftInFile)
        Utils.skipFully(current, skipInThis)
        leftInFile -= skipInThis
        toSkip -= skipInThis
      }

      true
    }

    def readInto(out: BufferedOutputStream, digest: MessageDigest, count: Long): Long = {
      val buffer = new Array[Byte](8192)
      var done = 0L

      while (done < count) {
        if (current == null || leftInFile == 0) {
          if (!openNext()) return done
        }

        var want = count - done
        if (leftInFile < want) want = leftInFile
        if (buffer.length < want) want = buffer.length

        val n = current.read(buffer, 0, want.toInt)
        if (n < 0) {
          leftInFile = 0
        } else {
          out.write(buffer, 0, n)
          digest.update(buffer, 0, n)
          done += n
          leftInFile -= n
        }
      }

      done
    }
  }

  def write(plan: Plan, files: List[SourceFile], emptyDirs: List[String],
            config: Config): Either[String, Manifest] = {
    Utils.ensureDir(config.workDirectory)
    val setId = Utils.generateId()

    val sources = scala.collection.mutable.ListBuffer.empty[SourceFile]
    var offset = 0L
    for (sf <- files.sortBy(_.relativePath)) {
      val checksum = Utils.sha256(new File(sf.absolutePath))
      sources += sf.copy(offset = offset, checksum = checksum)
      offset += sf.size
    }

    Logger.log("Начало записи набора " + plan.setName + ", частей: " + plan.parts.size)
    println()
    println("Идентификатор набора: " + setId)

    writeParts(setId, plan, sources.toList, emptyDirs, Nil, config)
  }

  def resume(manifest: Manifest, config: Config): Either[String, Manifest] = {
    if (manifest.completed) {
      Left("Набор уже завершён")
    } else {
      val written = manifest.parts.take(manifest.partsWritten)
      val remaining = manifest.parts.drop(manifest.partsWritten)

      if (remaining.isEmpty) {
        val plan = Plan(
          manifest.name,
          manifest.sourceFiles.map(_.size).sum,
          manifest.parts,
          manifest.mediaNames.zipWithIndex.map { case (n, i) =>
            Media(i + 1, n, "", 0L, 0L, Long.MaxValue)
          }
        )

        val finished = buildManifest(manifest.setId, plan, manifest.sourceFiles,
          manifest.parts, manifest.emptyDirs, completed = true)

        ManifestIO.save(finished, config.workDirectory + "/" + config.manifestFile) match {
          case Left(err) => Logger.error(err.message)
          case Right(_)  => ()
        }

        Right(finished)
      } else {
        println()
        println("Продолжение набора " + manifest.name)
        println("  Записано частей: " + written.size + " из " + manifest.parts.size)
        println("  Следующая часть: " + remaining.head.number)
        writeRemaining(manifest, remaining, config)
      }
    }
  }

  private def writeParts(setId: String, plan: Plan, sources: List[SourceFile],
                         emptyDirs: List[String], already: List[Part],
                         config: Config): Either[String, Manifest] = {
    val skipBytes = already.map(_.size).sum
    val reader = new StreamReader(sources, skipBytes)

    val written = scala.collection.mutable.ListBuffer.empty[Part]
    written ++= already

    var failure: Option[String] = None

    try {
      var mediaIndex = 0

      while (mediaIndex < plan.mediaList.size && failure.isEmpty) {
        val media = plan.mediaList(mediaIndex)
        val onMedia = plan.parts.filter(_.mediaNumber == media.number).sortBy(_.number)
        val alreadyOnMedia = already.filter(_.mediaNumber == media.number)
        val toWrite = onMedia.filterNot(p => alreadyOnMedia.exists(_.number == p.number))

        if (toWrite.nonEmpty) {
          println()
          println("Носитель " + media.number + " из " + plan.mediaList.size + ": " + media.name)
          println("Путь: " + media.path)
          
          val info = ManifestIO.loadMediaInfo(media.path, config).getOrElse(None)

          info match {
            case Some(m) =>
              val infoSetId = m.getOrElse("setId", "")
              val infoNum = Utils.parsePositiveInt(m.getOrElse("mediaNumber", "")).getOrElse(0)

              if (infoSetId != "" && infoSetId != setId) {
                failure = Some("Носитель " + media.name + " принадлежит другому набору")
              } else if (infoNum != media.number) {
                failure = Some("На носителе " + media.name + " неверный номер: " +
                  m.getOrElse("mediaNumber", "?"))
              }

            case None => ()
          }

          if (failure.isEmpty && !Utils.askYesNo("  Носитель подключён")) {
            failure = Some("Запись прервана пользователем")
          }

          if (failure.isEmpty) {
            val dir = new File(media.path)
            val needed = toWrite.map(_.size).sum

            if (!dir.isDirectory) {
              failure = Some("Носитель недоступен: " + media.path)
            } else if (!dir.canWrite) {
              failure = Some("Носитель защищён от записи: " + media.path)
            } else if (dir.getUsableSpace < needed) {
              failure = Some("На носителе " + media.name + " недостаточно места.\n" +
                "Требуется: " + Utils.formatSize(needed) +
                ", свободно: " + Utils.formatSize(dir.getUsableSpace))
            } else {
              Logger.log("Запись на носитель " + media.number + ": " + media.name)

              var partIndex = 0
              while (partIndex < toWrite.size && failure.isEmpty) {
                val part = toWrite(partIndex)
                val target = new File(dir, part.fileName)

                writePart(target, part.size, reader, config) match {
                  case Left(err) =>
                    failure = Some(err)
                  case Right(checksum) =>
                    written += part.copy(checksum = checksum)
                    println("  " + part.fileName + "  " + Utils.formatSize(part.size) +
                      "  записана и проверена")
                }

                partIndex += 1
              }

              if (failure.isEmpty) {
                ManifestIO.saveMediaInfo(setId, plan.setName, media, plan.mediaList.size,
                  onMedia.map(_.number), completed = true, config, media.path) match {
                  case Left(err) => Logger.error(err.message)
                  case Right(_)  => ()
                }

                val state = buildManifest(setId, plan, sources, written.toList, emptyDirs,
                  completed = false)

                ManifestIO.save(state, config.workDirectory + "/state.txt") match {
                  case Left(err) => Logger.error(err.message)
                  case Right(_)  => ()
                }

                if (media.number < plan.mediaList.size) {
                  println()
                  println("Носитель " + media.number + " из " + plan.mediaList.size +
                    " успешно записан и проверен.")
                  println("Можно безопасно отключить: " + media.name)
                }
              }
            }
          }
        }

        mediaIndex += 1
      }

      failure match {
        case Some(err) =>
          println()
          println("Запись приостановлена.")
          println("Причина: " + err)
          if (written.nonEmpty) {
            println("Успешно записанные части сохранены: " + written.map(_.number).mkString(", "))
          }
          Logger.error("Запись набора " + plan.setName + " прервана: " + err)
          Left(err)

        case None =>
          val finished = buildManifest(setId, plan, sources, written.toList, emptyDirs,
            completed = true)
          val first = plan.mediaList.head
          val manifestPath = first.path + "/" + config.manifestFile

          ManifestIO.save(finished, manifestPath) match {
            case Right(_) =>
              println()
              println("Манифест сохранён: " + manifestPath)
              println("Набор " + plan.setName + " готов")
              Logger.log("Набор " + plan.setName + " записан, частей: " + written.size)
              Right(finished)

            case Left(err) =>
              val backup = config.workDirectory + "/" + config.manifestFile
              ManifestIO.save(finished, backup) match {
                case Left(e)  => Logger.error(e.message)
                case Right(_) => ()
              }
              println()
              println("Не удалось записать манифест на первый носитель: " + err.message)
              println("Манифест сохранён во временный каталог: " + backup)
              println("Подключите " + first.name + " и повторите запись манифеста")
              Logger.error(err.message)
              Right(finished)
          }
      }
    } finally reader.close()
  }

  private def writeRemaining(manifest: Manifest, remaining: List[Part],
                             config: Config): Either[String, Manifest] = {
    val mediaList = scala.collection.mutable.ListBuffer.empty[Media]
    val neededNumbers = remaining.map(_.mediaNumber).distinct

    for (num <- neededNumbers.sorted) {
      val name = manifest.mediaNames.lift(num - 1).getOrElse("носитель " + num)
      val path = Utils.prompt("  Путь к носителю " + num + " (" + name + ")")
      val dir = new File(path)

      if (dir.isDirectory) {
        mediaList += Media(num, name, dir.getAbsolutePath, dir.getUsableSpace,
          config.reservedSpacePerMedia, Long.MaxValue)
      }
    }

    if (mediaList.size != neededNumbers.size) {
      Left("Не все носители доступны для продолжения")
    } else {
      val plan = Plan(manifest.name, manifest.sourceFiles.map(_.size).sum,
        manifest.parts, mediaList.toList)

      writeParts(manifest.setId, plan, manifest.sourceFiles, manifest.emptyDirs,
        manifest.parts.take(manifest.partsWritten), config)
    }
  }

  private def buildManifest(setId: String, plan: Plan, sources: List[SourceFile],
                            parts: List[Part], emptyDirs: List[String],
                            completed: Boolean): Manifest = {
    Manifest(
      setId = setId,
      name = plan.setName,
      createdAt = LocalDateTime.now(),
      mediaCount = plan.mediaList.size,
      mediaNames = plan.mediaList.map(_.name),
      parts = parts.sortBy(_.number),
      sourceFiles = sources,
      emptyDirs = emptyDirs,
      completed = completed,
      partsWritten = parts.size
    )
  }

  private def writePart(target: File, size: Long, reader: StreamReader,
                        config: Config): Either[String, String] = {
    val out = new BufferedOutputStream(new FileOutputStream(target))

    try {
      val digest = MessageDigest.getInstance("SHA-256")
      val got = reader.readInto(out, digest, size)
      out.flush()

      val calculated = digest.digest().map(b => f"$b%02x").mkString

      if (got != size) {
        Left("Не удалось прочитать данные для " + target.getName +
          ": ожидалось " + size + " байт, получено " + got)
      } else if (config.verifyAfterWrite) {
        val actualSize = target.length()

        if (actualSize != size) {
          Left("Размер " + target.getName + " не совпадает: записано " +
            actualSize + ", ожидалось " + size)
        } else {
          val onDisk = Utils.sha256(target)
          if (onDisk != calculated)
            Left("Контрольная сумма " + target.getName + " не совпадает после записи")
          else Right(onDisk)
        }
      } else {
        Right(calculated)
      }
    } catch {
      case e: Exception => Left("Ошибка записи " + target.getName + ": " + e.getMessage)
    } finally {
      try out.close() catch { case _: Exception => () }
    }
  }
}