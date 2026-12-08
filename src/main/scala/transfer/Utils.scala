package transfer

import java.io.{BufferedInputStream, BufferedOutputStream, File, FileInputStream}
import java.security.MessageDigest
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import scala.io.StdIn

object Utils {
  def parsePositiveInt(text: String): Option[Int] =
    text.trim.toIntOption.filter(_ > 0)
  
  def parseSizeOption(text: String): Option[Long] = {
    val t = text.trim.toUpperCase.replace(" ", "")
    val (numStr, unit) = t.span(c => c.isDigit || c == '.' || c == ',')

    val mult = unit match {
      case "" | "B" => Some(1L)
      case "KB"     => Some(1024L)
      case "MB"     => Some(1024L * 1024)
      case "GB"     => Some(1024L * 1024 * 1024)
      case "TB"     => Some(1024L * 1024 * 1024 * 1024)
      case _        => None
    }

    for {
      num <- numStr.replace(',', '.').toDoubleOption
      m   <- mult
    } yield (num * m).toLong
  }

  def sha256(file: File): String = {
    val digest = MessageDigest.getInstance("SHA-256")
    val in = new BufferedInputStream(new FileInputStream(file))
    val buffer = new Array[Byte](8192)

    try {
      var n = in.read(buffer)
      while (n > 0) {
        digest.update(buffer, 0, n)
        n = in.read(buffer)
      }
      digest.digest().map(b => f"$b%02x").mkString
    } finally in.close()
  }

  def skipFully(in: BufferedInputStream, count: Long): Unit = {
    var left = count
    while (left > 0) {
      val skipped = in.skip(left)
      if (skipped <= 0) {
        if (in.read() < 0) left = 0 else left -= 1
      } else left -= skipped
    }
  }

  def copyFully(in: BufferedInputStream, out: BufferedOutputStream, count: Long): Unit = {
    val buffer = new Array[Byte](8192)
    var left = count

    while (left > 0) {
      val n = in.read(buffer, 0, math.min(buffer.length.toLong, left).toInt)
      if (n < 0) throw new java.io.EOFException("Файл короче ожидаемого")
      out.write(buffer, 0, n)
      left -= n
    }
  }

  def formatSize(bytes: Long): String = {
    if (bytes < 1024) bytes + " B"
    else if (bytes < 1024L * 1024) f"${bytes / 1024.0}%.1f KB"
    else if (bytes < 1024L * 1024 * 1024) f"${bytes / (1024.0 * 1024)}%.1f MB"
    else f"${bytes / (1024.0 * 1024 * 1024)}%.2f GB"
  }
  
  def prompt(msg: String): String = {
    print(msg + ": ")
    val line = StdIn.readLine()
    if (line == null) "" else line.trim
  }

  def askYesNo(msg: String): Boolean = {
    val answer = prompt(msg + " (да/нет)").toLowerCase
    answer == "д" || answer == "да" || answer == "y" ||
      answer == "yes" || answer == "+" || answer == "1"
  }

  def generateId(): String = java.util.UUID.randomUUID().toString.take(6)

  def ensureDir(path: String): Unit = {
    val dir = new File(path)
    if (!dir.exists()) dir.mkdirs()
  }

  def unquote(s: String): String = {
    val t = s.trim
    if (t.length >= 2 && t.startsWith("\"") && t.endsWith("\"")) t.substring(1, t.length - 1)
    else t
  }
}

object Logger {
  private var file: String = "transfer.log"
  private val fmt = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")

  def init(path: String): Unit = file = path

  def log(message: String): Unit = {
    try {
      val out = new java.io.PrintWriter(
        new java.io.OutputStreamWriter(new java.io.FileOutputStream(file, true), "UTF-8")
      )
      try out.println(LocalDateTime.now().format(fmt) + "  " + message)
      finally out.close()
    } catch {
      case _: Exception => ()
    }
  }

  def error(message: String): Unit = log("ОШИБКА: " + message)
}