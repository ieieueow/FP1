package transfer

import java.io.{BufferedInputStream, BufferedOutputStream, File, FileInputStream, FileOutputStream}
import scala.collection.mutable

object Restorer {
  def run(manifest: Manifest, outputDir: String, config: Config): Either[String, String] = {
    if (!manifest.completed) {
      Left("Набор не завершён: восстановление невозможно")
    } else {
      val totalNeeded = manifest.sourceFiles.map(_.size).sum
      val outDir = new File(outputDir)
      val free = if (outDir.exists()) outDir.getUsableSpace else new File(".").getUsableSpace

      println("\nНабор: " + manifest.name)
      println("Носителей: " + manifest.mediaCount)
      println("Частей: " + manifest.parts.size)
      println("Исходных файлов: " + manifest.sourceFiles.size)
      println("Исходный объём: " + Utils.formatSize(totalNeeded))
      println("Каталог восстановления: " + outDir.getAbsolutePath)

      if (free < totalNeeded) {
        Left("Недостаточно места для восстановления: нужно " +
          Utils.formatSize(totalNeeded) + ", свободно " + Utils.formatSize(free))
      } else {
        collectParts(manifest, config).flatMap { parts =>
          outDir.mkdirs()
          extract(manifest, parts, outDir, config)
        }
      }
    }
  }

  private def collectParts(manifest: Manifest, config: Config): Either[String, Map[Int, File]] = {
    val result = mutable.Map.empty[Int, File]
    var failure: Option[String] = None
    var mediaNumber = 1

    while (mediaNumber <= manifest.mediaCount && failure.isEmpty) {
      val name = manifest.mediaNames.lift(mediaNumber - 1).getOrElse("носитель " + mediaNumber)

      println("\nНоситель " + mediaNumber + " из " + manifest.mediaCount + ": " + name)
      val path = Utils.prompt("  Путь к носителю")
      val dir = new File(path)

      if (!dir.isDirectory) {
        failure = Some("Носитель " + mediaNumber + " недоступен: " + path)
      } else {
        val info = ManifestIO.loadMediaInfo(path, config).getOrElse(None)

        info match {
          case Some(m) =>
            val setId = m.getOrElse("setId", "")
            val num = Utils.parsePositiveInt(m.getOrElse("mediaNumber", "")).getOrElse(0)

            if (setId != manifest.setId)
              failure = Some("Носитель " + mediaNumber + " из другого набора (" + setId + ")")
            else if (num != mediaNumber)
              failure = Some("Неверный номер носителя: " + num + ", ожидался " + mediaNumber)

          case None => ()
        }

        if (failure.isEmpty) {
          val onMedia = manifest.parts.filter(_.mediaNumber == mediaNumber).sortBy(_.number)
          var i = 0

          while (i < onMedia.size && failure.isEmpty) {
            val part = onMedia(i)
            val file = new File(dir, part.fileName)

            if (!file.exists()) {
              failure = Some("Часть " + part.fileName + " отсутствует на носителе " + mediaNumber)
            } else {
              val actual = Utils.sha256(file)
              if (actual != part.checksum) {
                failure = Some("Часть " + part.fileName + " повреждена. Ожидалось " +
                  part.checksum + ", получено " + actual)
              } else {
                result(part.number) = file
              }
            }

            i += 1
          }

          if (failure.isEmpty) println("  Все части носителя прочитаны и проверены")
        }
      }

      mediaNumber += 1
    }

    failure.toLeft(result.toMap)
  }

  private def resolveTarget(target: File, mode: String): Either[String, File] = {
    if (!target.exists()) Right(target)
    else if (mode == "forbid") Left("Файл уже существует: " + target.getPath)
    else if (mode == "overwrite") Right(target)
    else if (mode == "rename") {
      var i = 1
      var candidate = new File(target.getParentFile, target.getName + "." + i)
      while (candidate.exists()) {
        i += 1
        candidate = new File(target.getParentFile, target.getName + "." + i)
      }
      Right(candidate)
    } else if (mode == "ask") {
      if (Utils.askYesNo("Перезаписать " + target.getPath)) Right(target)
      else Left("Восстановление отменено пользователем")
    } else {
      Left("Неизвестный режим перезаписи: " + mode)
    }
  }

  private def extract(manifest: Manifest, parts: Map[Int, File], outDir: File,
                      config: Config): Either[String, String] = {
    val ordered = manifest.parts.sortBy(_.number)

    if (ordered.isEmpty) return Left("В манифесте нет частей")

    println("\nВосстановление файлов...")

    var partIndex = 0
    var in: BufferedInputStream = null
    var failure: Option[String] = None

    def closeCurrent(): Unit = {
      if (in != null) in.close()
      in = null
    }

    def openCurrent(): Either[String, Unit] = {
      if (partIndex >= ordered.size) {
        Left("Данные в частях закончились раньше, чем восстановлены файлы")
      } else {
        closeCurrent()
        in = new BufferedInputStream(new FileInputStream(parts(ordered(partIndex).number)))
        Right(())
      }
    }

    def readInto(out: BufferedOutputStream, count: Long): Either[String, Unit] = {
      val buffer = new Array[Byte](8192)
      var done = 0L
      var error: Option[String] = None

      while (done < count && error.isEmpty) {
        if (in == null) {
          openCurrent() match {
            case Left(err) => error = Some(err)
            case Right(_)  => ()
          }
        }

        if (error.isEmpty) {
          val want = math.min(buffer.length.toLong, count - done).toInt
          val n = in.read(buffer, 0, want)

          if (n < 0) {
            partIndex += 1
            closeCurrent()

            if (partIndex >= ordered.size) {
              error = Some("Данные в частях закончились раньше, чем восстановлены файлы")
            } else {
              in = new BufferedInputStream(new FileInputStream(parts(ordered(partIndex).number)))
            }
          } else {
            out.write(buffer, 0, n)
            done += n
          }
        }
      }

      error.toLeft(())
    }

    try {
      val sorted = manifest.sourceFiles.sortBy(_.offset)
      var fileIndex = 0
      var writtenFiles = 0

      while (fileIndex < sorted.size && failure.isEmpty) {
        val sf = sorted(fileIndex)
        val original = new File(outDir, sf.relativePath)
        if (original.getParentFile != null) original.getParentFile.mkdirs()

        resolveTarget(original, config.overwriteMode) match {
          case Left(err) =>
            failure = Some(err)

          case Right(target) =>
            val out = new BufferedOutputStream(new FileOutputStream(target))
            try {
              readInto(out, sf.size) match {
                case Left(err) =>
                  failure = Some(err)
                case Right(_) =>
                  writtenFiles += 1
                  if (sf.lastModified > 0) target.setLastModified(sf.lastModified)
              }
            } finally out.close()
        }

        fileIndex += 1
      }

      if (failure.isEmpty) {
        manifest.emptyDirs.foreach { d =>
          val dir = new File(outDir, d)
          if (!dir.exists()) dir.mkdirs()
        }
      }

      failure match {
        case Some(err) => Left(err)

        case None =>
          val broken = manifest.sourceFiles.filter { sf =>
            val target = new File(outDir, sf.relativePath)
            !target.exists() || Utils.sha256(target) != sf.checksum
          }.map(_.relativePath)

          if (broken.nonEmpty) {
            Left("Восстановление завершено с ошибками.\nФайлов восстановлено: " +
              writtenFiles + "\nНе прошли проверку: " + broken.mkString(", "))
          } else {
            Logger.log("Восстановление набора " + manifest.name + ": файлов " + writtenFiles)
            Right("Восстановление завершено.\nКаталог: " + outDir.getAbsolutePath +
              "\nФайлов восстановлено: " + writtenFiles +
              "\nВсе файлы прошли проверку контрольных сумм")
          }
      }
    } catch {
      case e: Exception => Left("Ошибка восстановления: " + e.getMessage)
    } finally closeCurrent()
  }
}