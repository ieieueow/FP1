package transfer

import java.io.{File, FileOutputStream, OutputStreamWriter, PrintWriter}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import scala.collection.mutable
import scala.io.Source
import scala.util.control.NonFatal

object ManifestIO {
  private val timeFormat = DateTimeFormatter.ISO_LOCAL_DATE_TIME

  private def parseLines(path: String): List[String] = {
    val source = Source.fromFile(path, "UTF-8")
    try source.getLines().map(_.trim).filter(_.nonEmpty).toList
    finally source.close()
  }

  def save(manifest: Manifest, path: String): Either[StorageError, Unit] = {
    try {
      val file = new File(path)
      if (file.getParentFile != null) file.getParentFile.mkdirs()

      val out = new PrintWriter(new OutputStreamWriter(new FileOutputStream(file), "UTF-8"))
      try {
        out.println("format=transfer-manifest-1")
        out.println("setId=" + manifest.setId)
        out.println("name=" + manifest.name)
        out.println("createdAt=" + manifest.createdAt.format(timeFormat))
        out.println("mediaCount=" + manifest.mediaCount)
        out.println("mediaNames=" + manifest.mediaNames.mkString(";"))
        out.println("completed=" + manifest.completed)
        out.println("partsWritten=" + manifest.partsWritten)

        manifest.emptyDirs.foreach(d => out.println("emptyDir=" + d))

        manifest.sourceFiles.sortBy(_.offset).foreach { sf =>
          out.println("[file]")
          out.println("relativePath=" + sf.relativePath)
          out.println("size=" + sf.size)
          out.println("offset=" + sf.offset)
          out.println("checksum=" + sf.checksum)
          out.println("lastModified=" + sf.lastModified)
        }

        manifest.parts.sortBy(_.number).foreach { p =>
          out.println("[part]")
          out.println("number=" + p.number)
          out.println("fileName=" + p.fileName)
          out.println("mediaNumber=" + p.mediaNumber)
          out.println("size=" + p.size)
          out.println("checksum=" + p.checksum)
        }
      } finally out.close()

      Right(())
    } catch {
      case NonFatal(e) => Left(StorageError.WriteFailed(path, e.getMessage))
    }
  }

  def load(path: String): Either[StorageError, Manifest] = {
    val file = new File(path)

    if (!file.exists()) {
      Left(StorageError.NotFound(path))
    } else {
      try {
        val lines = parseLines(path)

        val params = mutable.Map.empty[String, String]
        val files = mutable.ListBuffer.empty[Map[String, String]]
        val parts = mutable.ListBuffer.empty[Map[String, String]]
        val emptyDirs = mutable.ListBuffer.empty[String]

        var buffer = mutable.Map.empty[String, String]
        var section = ""

        def flush(): Unit = {
          if (buffer.nonEmpty) {
            if (section == "file") files += buffer.toMap
            else if (section == "part") parts += buffer.toMap
            buffer = mutable.Map.empty[String, String]
          }
        }
        
        lines.foreach { line =>
          if (line == "[file]") { flush(); section = "file" }
          else if (line == "[part]") { flush(); section = "part" }
          else {
            val idx = line.indexOf('=')
            if (idx > 0) {
              val k = line.substring(0, idx)
              val v = line.substring(idx + 1)
              if (section == "") {
                if (k == "emptyDir") emptyDirs += v else params += (k -> v)
              } else {
                buffer += (k -> v)
              }
            }
          }
        }
        flush()

        val sourceFiles = files.toList.map { m =>
          SourceFile(
            m.getOrElse("relativePath", ""),
            "",
            m.getOrElse("size", "0").toLong,
            m.getOrElse("offset", "0").toLong,
            m.getOrElse("checksum", ""),
            m.getOrElse("lastModified", "0").toLong
          )
        }

        val partList = parts.toList.map { m =>
          Part(
            m.getOrElse("number", "0").toInt,
            m.getOrElse("fileName", ""),
            m.getOrElse("mediaNumber", "0").toInt,
            m.getOrElse("size", "0").toLong,
            m.getOrElse("checksum", "")
          )
        }

        val createdAt = LocalDateTime.parse(params.getOrElse("createdAt", ""), timeFormat)

        val mediaNames = params.get("mediaNames")
          .filter(_.nonEmpty)
          .map(_.split(";").toList)
          .getOrElse(Nil)

        Right(Manifest(
          params.getOrElse("setId", "unknown"),
          params.getOrElse("name", "unknown"),
          createdAt,
          params.getOrElse("mediaCount", "0").toInt,
          mediaNames,
          partList,
          sourceFiles,
          emptyDirs.toList,
          params.getOrElse("completed", "false").toBoolean,
          params.getOrElse("partsWritten", "0").toInt
        ))
      } catch {
        case NonFatal(e) => Left(StorageError.ReadFailed(path, e.getMessage))
      }
    }
  }

  def saveMediaInfo(setId: String, setName: String, media: Media, totalMedia: Int,
                    partNumbers: List[Int], completed: Boolean,
                    config: Config, mediaPath: String): Either[StorageError, Unit] = {
    val file = new File(new File(mediaPath), config.mediaDescriptorFile)

    try {
      val out = new PrintWriter(new OutputStreamWriter(new FileOutputStream(file), "UTF-8"))
      try {
        out.println("format=transfer-media-1")
        out.println("setId=" + setId)
        out.println("setName=" + setName)
        out.println("mediaNumber=" + media.number)
        out.println("mediaName=" + media.name)
        out.println("totalMedia=" + totalMedia)
        out.println("parts=" + partNumbers.sorted.mkString(","))
        out.println("writeCompleted=" + completed)
      } finally out.close()

      Right(())
    } catch {
      case NonFatal(e) => Left(StorageError.WriteFailed(file.getPath, e.getMessage))
    }
  }
  
  def loadMediaInfo(mediaPath: String, config: Config): Either[StorageError, Option[Map[String, String]]] = {
    val file = new File(new File(mediaPath), config.mediaDescriptorFile)

    if (!file.exists()) {
      Right(None)
    } else {
      try {
        val lines = parseLines(file.getPath)
        val result = lines.flatMap { line =>
          val idx = line.indexOf('=')
          if (idx > 0) Some(line.substring(0, idx) -> line.substring(idx + 1)) else None
        }.toMap

        Right(Some(result))
      } catch {
        case NonFatal(e) => Left(StorageError.ReadFailed(file.getPath, e.getMessage))
      }
    }
  }
}