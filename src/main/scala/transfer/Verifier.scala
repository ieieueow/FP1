package transfer

import java.io.File

object Verifier {
  case class PartCheck(part: Part, status: String)

  def run(manifest: Manifest, config: Config): Either[String, List[PartCheck]] = {
    if (!manifest.completed) {
      Left("Набор не был завершён: манифест помечен как незавершённый")
    } else {
      println("\nПроверка набора " + manifest.name)
      println("Частей: " + manifest.parts.size)
      println("Носителей: " + manifest.mediaCount + "\n")

      val results = scala.collection.mutable.ListBuffer.empty[PartCheck]
      val extraParts = scala.collection.mutable.ListBuffer.empty[String]

      var mediaNumber = 1
      while (mediaNumber <= manifest.mediaCount) {
        val name = manifest.mediaNames.lift(mediaNumber - 1).getOrElse("носитель " + mediaNumber)

        println("Носитель " + mediaNumber + " из " + manifest.mediaCount + ": " + name)
        val path = Utils.prompt("  Путь к носителю")
        val dir = new File(path)

        if (!dir.isDirectory) {
          println("  Носитель недоступен")
          results ++= manifest.parts.filter(_.mediaNumber == mediaNumber)
            .map(p => PartCheck(p, "носитель недоступен: " + path))
        } else {
          val info = ManifestIO.loadMediaInfo(path, config).getOrElse(None)

          info match {
            case Some(m) =>
              val setId = m.getOrElse("setId", "")
              val num = Utils.parsePositiveInt(m.getOrElse("mediaNumber", "")).getOrElse(0)

              if (setId != manifest.setId) println("  Носитель из другого набора (" + setId + ")")
              else if (num != mediaNumber) println("  Неверный номер носителя: " + num)
              else println("  Описание носителя соответствует набору")

            case None =>
              println("  Описание носителя не найдено, проверяем только части")
          }

          val checks = manifest.parts.filter(_.mediaNumber == mediaNumber).sortBy(_.number).map { part =>
            val file = new File(dir, part.fileName)

            val status =
              if (!file.exists()) "часть отсутствует"
              else if (file.length() != part.size)
                "неверный размер: " + file.length() + ", ожидался " + part.size
              else {
                val actual = Utils.sha256(file)
                if (actual != part.checksum) "контрольная сумма не совпадает" else "успешно"
              }

            println("  " + part.fileName + ": " + status)
            PartCheck(part, status)
          }

          results ++= checks

          val expected = manifest.parts.filter(_.mediaNumber == mediaNumber).map(_.fileName).toSet
          val present = Option(dir.listFiles()).toList.flatten
            .filter(f => f.isFile && f.getName.contains(".part"))
            .map(_.getName)
            .toSet

          val extra = present -- expected
          if (extra.nonEmpty) {
            println("  Лишние части: " + extra.toList.sorted.mkString(", "))
            extraParts ++= extra.toList.sorted.map(e => "носитель " + mediaNumber + ": " + e)
          }
        }

        mediaNumber += 1
      }

      val broken = results.filter(_.status != "успешно").toList

      if (broken.isEmpty && extraParts.isEmpty) {
        Right(results.toList)
      } else {
        val brokenReport = broken.map { pc =>
          "Повреждена часть: " + pc.part.fileName + "\n" +
            "Носитель: " + pc.part.mediaNumber + "\n" +
            "Ожидаемый размер: " + pc.part.size + "\n" +
            "Ожидаемая контрольная сумма: " + pc.part.checksum + "\n" +
            "Причина: " + pc.status + "\n"
        }.mkString("\n")

        val extraReport =
          if (extraParts.isEmpty) ""
          else "Лишние части:\n" + extraParts.mkString("\n") + "\n"

        Left("Восстановление полного набора невозможно.\n\n" + brokenReport + extraReport)
      }
    }
  }
}