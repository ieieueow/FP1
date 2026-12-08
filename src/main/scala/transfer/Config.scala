package transfer

import java.io.File
import scala.io.Source
import scala.util.control.NonFatal

case class Config(
                   workDirectory: String,
                   logFile: String,
                   defaultPartSize: Long,
                   minimumPartSize: Long,
                   maxPartSizeOnMedia: Long,
                   reservedSpacePerMedia: Long,
                   verifyAfterWrite: Boolean,
                   checksumAlgorithm: String,
                   overwriteMode: String,
                   preserveEmptyDirectories: Boolean,
                   fileNameTemplate: String,
                   manifestFile: String,
                   mediaDescriptorFile: String,
                   archiveEnabled: Boolean,
                   archiveCommand: String,
                   archiveFormat: String,
                   compressionLevel: Int
                 )

object Config {
  val defaults: Config = Config(
    "transfer-work", "transfer.log",
    2L * 1024 * 1024 * 1024,
    64L * 1024 * 1024,
    4L * 1024 * 1024 * 1024,
    500L * 1024 * 1024,
    verifyAfterWrite = true, "SHA-256", "ask", preserveEmptyDirectories = true,
    "{setName}.part{number}", "manifest.txt", "media-info.txt",
    archiveEnabled = false, "7z", "7z", 0
  )

  def load(path: String): Either[StorageError, Config] = {
    val file = new File(path)

    if (!file.exists()) {
      Left(StorageError.NotFound(path))
    } else {
      try {
        val src = Source.fromFile(file, "UTF-8")
        val lines =
          try src.getLines().map(_.trim).filter(l => l.nonEmpty && !l.startsWith("#")).toList
          finally src.close()

        val params = lines.flatMap { line =>
          val idx = line.indexOf('=')
          if (idx > 0) Some(line.substring(0, idx).trim -> line.substring(idx + 1).trim)
          else None
        }.toMap

        def get(key: String, defValue: String): String = params.getOrElse(key, defValue)

        def size(key: String, defValue: String): Either[StorageError, Long] =
          Utils.parseSizeOption(get(key, defValue))
            .toRight(StorageError.ReadFailed(path, "неверный размер " + key))
        
        for {
          defSize <- size("defaultPartSize", "2GB")
          minSize <- size("minimumPartSize", "64MB")
          maxSize <- size("maxPartSizeOnMedia", "4GB")
          reserve <- size("reservedSpacePerMedia", "500MB")
        } yield Config(
          get("workDirectory", defaults.workDirectory),
          get("logFile", defaults.logFile),
          defSize,
          minSize,
          maxSize,
          reserve,
          get("verifyAfterWrite", "true").toBoolean,
          get("checksumAlgorithm", defaults.checksumAlgorithm),
          get("overwriteMode", defaults.overwriteMode),
          get("preserveEmptyDirectories", "true").toBoolean,
          get("fileNameTemplate", defaults.fileNameTemplate),
          get("manifestFile", defaults.manifestFile),
          get("mediaDescriptorFile", defaults.mediaDescriptorFile),
          get("archiveEnabled", "false").toBoolean,
          get("archiveCommand", defaults.archiveCommand),
          get("archiveFormat", defaults.archiveFormat),
          get("compressionLevel", "0").toInt
        )
      } catch {
        case NonFatal(e) => Left(StorageError.ReadFailed(path, e.getMessage))
      }
    }
  }

  def validate(cfg: Config): Either[OpError, Config] = {
    if (cfg.minimumPartSize <= 0)
      Left(OpError.Invalid("Минимальный размер части должен быть больше нуля"))
    else if (cfg.defaultPartSize <= 0)
      Left(OpError.Invalid("Размер части должен быть больше нуля"))
    else if (cfg.minimumPartSize > cfg.defaultPartSize)
      Left(OpError.Invalid("Минимальный размер части не может превышать максимальный"))
    else if (cfg.maxPartSizeOnMedia < 0)
      Left(OpError.Invalid("Лимит размера части на носителе не может быть отрицательным"))
    else if (cfg.maxPartSizeOnMedia > 0 && cfg.minimumPartSize > cfg.maxPartSizeOnMedia)
      Left(OpError.Invalid("Минимальный размер части превышает лимит файловой системы"))
    else if (cfg.maxPartSizeOnMedia > 0 && cfg.defaultPartSize > cfg.maxPartSizeOnMedia)
      Left(OpError.Invalid("Размер части по умолчанию превышает лимит файловой системы"))
    else if (cfg.reservedSpacePerMedia < 0)
      Left(OpError.Invalid("Резерв места не может быть отрицательным"))
    else if (!cfg.fileNameTemplate.contains("{number}"))
      Left(OpError.Invalid("Шаблон имени части должен содержать {number}"))
    else if (!Set("ask", "overwrite", "rename", "forbid").contains(cfg.overwriteMode))
      Left(OpError.Invalid("Неизвестный режим перезаписи: " + cfg.overwriteMode))
    else if (cfg.archiveEnabled && cfg.archiveCommand.isEmpty)
      Left(OpError.Invalid("Не задана команда архиватора"))
    else if (cfg.archiveEnabled && !Set("tar", "zip", "7z").contains(cfg.archiveFormat))
      Left(OpError.Invalid("Неподдерживаемый формат архива: " + cfg.archiveFormat))
    else if (cfg.compressionLevel < 0 || cfg.compressionLevel > 9)
      Left(OpError.Invalid("Уровень сжатия должен быть от 0 до 9"))
    else
      Right(cfg)
  }
}