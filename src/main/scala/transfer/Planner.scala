package transfer

object Planner {
  private def fsLimit(config: Config): Long =
    if (config.maxPartSizeOnMedia > 0) config.maxPartSizeOnMedia else Long.MaxValue

  private def partSizeFor(media: Media, config: Config, remaining: Long): Long = {
    var size = config.defaultPartSize
    if (fsLimit(config) < size) size = fsLimit(config)
    if (media.availableSpace < size) size = media.availableSpace
    if (remaining < size) size = remaining
    size
  }

  def build(setName: String, files: List[SourceFile], media: List[Media],
            config: Config): Either[OpError, Plan] = {
    if (files.isEmpty) {
      Left(OpError.Invalid("В наборе нет исходных данных"))
    } else if (media.isEmpty) {
      Left(OpError.Invalid("Не подключено ни одного носителя"))
    } else {
      val total = files.map(_.size).sum
      val allowed = media.map(_.availableSpace).sum

      if (total > allowed) {
        Left(OpError.Invalid(
          "Недостаточно места для создания набора.\n\n" +
            "Требуется: " + Utils.formatSize(total) + "\n" +
            "Доступно с учётом резерва: " + Utils.formatSize(allowed) + "\n" +
            "Не хватает: " + Utils.formatSize(total - allowed) + "\n\n" +
            "Добавьте ещё один носитель или измените состав исходных данных."
        ))
      } else {
        val tooSmall = media.filter(m => partSizeFor(m, config, Long.MaxValue) < config.minimumPartSize)

        if (tooSmall.nonEmpty) {
          Left(OpError.Invalid(
            "Носитель не способен вместить даже одну часть: " + tooSmall.map(_.name).mkString(", ") + "\n" +
              "Минимальный размер части: " + Utils.formatSize(config.minimumPartSize)
          ))
        } else if (fsLimit(config) < config.minimumPartSize) {
          Left(OpError.Invalid(
            "Лимит файловой системы (" + Utils.formatSize(fsLimit(config)) + ") меньше " +
              "минимального размера части (" + Utils.formatSize(config.minimumPartSize) + ")"
          ))
        } else {
          val parts = distribute(setName, total, media, config)
          Right(Plan(setName, total, parts, media))
        }
      }
    }
  }
  
  private def distribute(setName: String, total: Long, media: List[Media],
                         config: Config): List[Part] = {
    var remaining = total
    var mediaIdx = 0
    var partNumber = 1
    val parts = scala.collection.mutable.ListBuffer.empty[Part]

    while (remaining > 0 && mediaIdx < media.length) {
      val mediaItem = media(mediaIdx)
      val used = parts.filter(_.mediaNumber == mediaItem.number).map(_.size).sum
      val free = mediaItem.availableSpace - used

      var size = config.defaultPartSize
      if (fsLimit(config) < size) size = fsLimit(config)
      if (free < size) size = free
      if (remaining < size) size = remaining

      if (size <= 0) {
        mediaIdx += 1
      } else if (size < config.minimumPartSize && size < remaining) {
        mediaIdx += 1
      } else {
        val fileName = nameFor(config.fileNameTemplate, setName, partNumber)
        parts += Part(partNumber, fileName, mediaItem.number, size, "")
        remaining -= size
        partNumber += 1
      }
    }

    parts.toList
  }

  def nameFor(template: String, setName: String, number: Int): String = {
    val numStr = f"$number%03d"
    template.replace("{setName}", setName).replace("{number}", numStr)
  }

  def describe(plan: Plan): String = {
    val header =
      "\nПлан набора " + plan.setName + "\n\n" +
        "Исходный объём: " + Utils.formatSize(plan.totalSize) + "\n" +
        "Носителей: " + plan.mediaList.size + "\n" +
        "Частей: " + plan.parts.size + "\n"

    val body = plan.mediaList.flatMap { mediaItem =>
      val onMedia = plan.parts.filter(_.mediaNumber == mediaItem.number).sortBy(_.number)

      if (onMedia.isEmpty) None
      else {
        val numbers = onMedia.map(_.number)
        val occupied = onMedia.map(_.size).sum
        val range =
          if (numbers.size == 1) numbers.head.toString
          else numbers.head + "–" + numbers.last

        Some(
          "\nНоситель " + mediaItem.number + ": " + mediaItem.name + "\n" +
            "Части: " + range + "\n" +
            "Будет записано: " + Utils.formatSize(occupied) + "\n" +
            "Останется: " + Utils.formatSize(mediaItem.availableSpace - occupied) + "\n"
        )
      }
    }.mkString

    header + body
  }
}