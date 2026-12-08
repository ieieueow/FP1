package transfer

sealed trait OpError {
  def message: String
}

object OpError {
  case object NoSet extends OpError {
    def message: String = "Сначала создайте набор: create-set <имя>"
  }

  case object NoMedia extends OpError {
    def message: String = "Носители не добавлены"
  }

  case class MediaNotFound(number: Int) extends OpError {
    def message: String = "Носитель " + number + " не найден"
  }

  case class SourceNotFound(path: String) extends OpError {
    def message: String = "Не найдено: " + path
  }

  case class DuplicatePath(paths: List[String]) extends OpError {
    def message: String =
      "Два объекта дают одинаковый относительный путь: " + paths.sorted.mkString(", ")
  }
  
  case class Invalid(text: String) extends OpError {
    def message: String = text
  }
}

sealed trait StorageError {
  def message: String
}

object StorageError {
  case class NotFound(path: String) extends StorageError {
    def message: String = "Файл не найден: " + path
  }

  case class ReadFailed(path: String, cause: String) extends StorageError {
    def message: String = "Не удалось прочитать " + path + ": " + cause
  }

  case class WriteFailed(path: String, cause: String) extends StorageError {
    def message: String = "Не удалось записать " + path + ": " + cause
  }
}

sealed trait AppError {
  def message: String
}

object AppError {
  case class ConfigUnavailable(cause: String) extends AppError {
    def message: String = "Конфигурация недоступна: " + cause
  }
}