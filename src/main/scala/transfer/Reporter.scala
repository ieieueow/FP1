package transfer

import java.io.{File, FileOutputStream, OutputStreamWriter, PrintWriter}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter

object Reporter {
  private val fmt = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")

  def writeManifestReport(manifest: Manifest, manifestPath: String, path: String): Unit = {
    val out = new PrintWriter(new OutputStreamWriter(new FileOutputStream(new File(path)), "UTF-8"))

    try {
      val total = manifest.sourceFiles.map(_.size).sum
      val withoutChecksum = manifest.parts.count(_.checksum == "")

      out.println("Отчёт о создании набора")
      out.println("Дата: " + LocalDateTime.now().format(fmt))
      out.println("Набор: " + manifest.name)
      out.println("Идентификатор: " + manifest.setId)
      out.println("Завершён: " + manifest.completed)
      out.println("Носителей: " + manifest.mediaCount + " (" + manifest.mediaNames.mkString(", ") + ")")
      out.println("Частей: " + manifest.parts.size + " (записано: " + manifest.partsWritten + ")")
      out.println("Исходных файлов: " + manifest.sourceFiles.size)
      out.println("Объём: " + Utils.formatSize(total))
      out.println("Манифест: " + manifestPath)

      out.println("\nРезультаты проверки частей:")
      out.println("  частей с контрольной суммой: " + (manifest.parts.size - withoutChecksum))
      out.println("  частей без контрольной суммы: " + withoutChecksum)

      out.println("\nПредупреждения:")
      if (withoutChecksum > 0) out.println("  - есть части без контрольной суммы")
      if (!manifest.completed) out.println("  - набор не завершён")
      if (withoutChecksum == 0 && manifest.completed) out.println("  нет")

      out.println("\nРаспределение частей:")
      manifest.parts.sortBy(_.number).foreach { p =>
        out.println("  " + p.fileName + "  носитель " + p.mediaNumber + "  " + Utils.formatSize(p.size))
      }

      out.println("\nИсходные файлы:")
      manifest.sourceFiles.sortBy(_.relativePath).take(200).foreach { sf =>
        out.println("  " + sf.relativePath + "  " + Utils.formatSize(sf.size))
      }
      if (manifest.sourceFiles.size > 200)
        out.println("  ... и ещё " + (manifest.sourceFiles.size - 200))
    } finally out.close()
  }

  def writeRestoreReport(manifest: Manifest, outputDir: String,
                         restored: Int, checked: Int, broken: List[String], path: String): Unit = {
    val out = new PrintWriter(new OutputStreamWriter(new FileOutputStream(new File(path)), "UTF-8"))

    try {
      out.println("Отчёт о восстановлении")
      out.println("Дата: " + LocalDateTime.now().format(fmt))
      out.println("Набор: " + manifest.name)
      out.println("Идентификатор: " + manifest.setId)
      out.println("Каталог: " + outputDir)
      out.println("Восстановлено файлов: " + restored)
      out.println("Проверено файлов: " + checked)
      out.println("Повреждённых/пропущенных: " + broken.size)

      broken.foreach(b => out.println("   " + b))

      out.println("Итоговый статус: " + (if (broken.isEmpty) "успешно" else "с ошибками"))
    } finally out.close()
  }

  def writeVerifyReport(manifest: Manifest, checks: List[Verifier.PartCheck],
                        extraParts: List[String], path: String): Unit = {
    val out = new PrintWriter(new OutputStreamWriter(new FileOutputStream(new File(path)), "UTF-8"))

    try {
      val ok = checks.count(_.status == "успешно")
      val bad = checks.size - ok

      out.println("Отчёт о проверке набора")
      out.println("Дата: " + LocalDateTime.now().format(fmt))
      out.println("Набор: " + manifest.name)
      out.println("Идентификатор: " + manifest.setId)
      out.println("Частей: " + manifest.parts.size)
      out.println("Носителей: " + manifest.mediaCount)
      out.println("Проверено успешно: " + ok)
      out.println("С ошибками: " + bad)

      if (bad > 0) {
        out.println("\nПроблемные части:")
        checks.filter(_.status != "успешно").foreach { pc =>
          out.println("   " + pc.part.fileName + " (носитель " + pc.part.mediaNumber + "): " + pc.status)
        }
      }

      if (extraParts.nonEmpty) {
        out.println("\nЛишние части:")
        extraParts.foreach(e => out.println("   " + e))
      }

      out.println("\nИтоговый статус: " + (if (bad == 0 && extraParts.isEmpty) "успешно" else "с ошибками"))
    } finally out.close()
  }
}