package transfer

import java.io.File

object Sources {
  def relativePath(of: File, base: File): String = {
    if (of == base) {
      base.getName
    } else {
      val basePath = base.toPath.toAbsolutePath.normalize()
      val filePath = of.toPath.toAbsolutePath.normalize()
      val rel = basePath.relativize(filePath).toString.replace('\\', '/')
      if (rel.isEmpty) base.getName else base.getName + "/" + rel
    }
  }

  def addFile(path: String, existing: List[SourceFile]): Either[OpError, List[SourceFile]] = {
    val file = new File(path)

    if (!file.exists()) Left(OpError.Invalid("Источник не существует: " + path))
    else if (!file.isFile) Left(OpError.Invalid("Ожидался файл, а не каталог: " + path))
    else if (!file.canRead) Left(OpError.Invalid("Файл недоступен для чтения: " + path))
    else {
      val rel = file.getName
      if (existing.exists(_.relativePath == rel)) Left(OpError.DuplicatePath(List(rel)))
      else {
        val newFile = SourceFile(rel, file.getAbsolutePath, file.length(), 0L, "", file.lastModified())
        Right(existing :+ newFile)
      }
    }
  }

  def addDirectory(path: String, existing: List[SourceFile]): Either[OpError, List[SourceFile]] = {
    val dir = new File(path)

    if (!dir.exists()) Left(OpError.Invalid("Источник не существует: " + path))
    else if (!dir.isDirectory) Left(OpError.Invalid("Ожидался каталог: " + path))
    else {
      val found = collect(dir)

      if (found.isEmpty) {
        Left(OpError.Invalid("В каталоге нет файлов: " + path))
      } else {
        val existingPaths = existing.map(_.relativePath).toSet
        val dups = found.map(_.relativePath).filter(existingPaths.contains).distinct.sorted

        if (dups.nonEmpty) Left(OpError.DuplicatePath(dups))
        else Right(existing ++ found)
      }
    }
  }
  
  def collect(dir: File): List[SourceFile] = {
    val result = scala.collection.mutable.ListBuffer.empty[SourceFile]

    def walk(f: File): Unit = {
      if (f.isDirectory) {
        val children = f.listFiles()
        if (children != null) children.sortBy(_.getName).foreach(walk)
      } else if (f.isFile && f.canRead) {
        result += SourceFile(relativePath(f, dir), f.getAbsolutePath, f.length(), 0L, "",
          f.lastModified())
      }
    }

    walk(dir)
    result.toList
  }

  def emptyDirs(dir: File): List[String] = {
    val result = scala.collection.mutable.ListBuffer.empty[String]

    def walk(f: File): Unit = {
      if (f.isDirectory) {
        val children = f.listFiles()
        if (children == null || children.isEmpty) result += relativePath(f, dir)
        else children.foreach(walk)
      }
    }

    walk(dir)
    result.toList
  }

  def unreadable(files: List[SourceFile]): List[SourceFile] =
    files.filter(sf => !new File(sf.absolutePath).canRead)

  def pathConflicts(files: List[SourceFile]): List[String] =
    files.groupBy(_.relativePath)
      .filter { case (_, list) => list.size > 1 }
      .keys.toList.sorted

  def withOffsets(files: List[SourceFile]): List[SourceFile] = {
    val sorted = files.sortBy(_.relativePath)
    val offsets = sorted.scanLeft(0L)((acc, sf) => acc + sf.size)
    sorted.zip(offsets).map { case (sf, offset) => sf.copy(offset = offset) }
  }
}