package transfer

sealed trait Command

object Command {
  case object Help extends Command
  case object Exit extends Command

  case class CreateSet(name: String) extends Command
  case object DeleteSet extends Command

  case class AddFile(path: String) extends Command
  case class AddDirectory(path: String) extends Command
  case class RemoveSource(path: String) extends Command
  case object ShowSources extends Command

  case class AddMedia(path: String) extends Command
  case class LimitMedia(number: Int, limit: Long) extends Command
  case class RemoveMedia(number: Int) extends Command
  case object ShowMedia extends Command

  case object MakePlan extends Command
  case object Write extends Command
  case object Resume extends Command

  case class Verify(path: Option[String]) extends Command
  case class Restore(output: Option[String]) extends Command
  case class ShowManifest(path: String) extends Command

  case object Reload extends Command
  
  def parseCommand(input: String): Option[Command] = {
    val trimmed = input.trim
    val spaceIdx = trimmed.indexOf(' ')
    val name = (if (spaceIdx < 0) trimmed else trimmed.substring(0, spaceIdx)).toLowerCase
    val arg = if (spaceIdx < 0) "" else trimmed.substring(spaceIdx + 1).trim

    name match {
      case "help"                          => Some(Help)
      case "exit" | "quit"                 => Some(Exit)

      case "create-set" if arg.nonEmpty    => Some(CreateSet(arg))
      case "delete-set"                    => Some(DeleteSet)

      case "add-file" if arg.nonEmpty      => Some(AddFile(arg))
      case "add-directory" if arg.nonEmpty => Some(AddDirectory(arg))
      case "remove-source" if arg.nonEmpty => Some(RemoveSource(arg))
      case "sources"                       => Some(ShowSources)

      case "add-media" if arg.nonEmpty     => Some(AddMedia(arg))
      case "remove-media"                  => Utils.parsePositiveInt(arg).map(n => RemoveMedia(n))
      case "media"                         => Some(ShowMedia)

      case "plan"                          => Some(MakePlan)
      case "write"                         => Some(Write)
      case "resume"                        => Some(Resume)

      case "verify"                        => Some(Verify(Option(arg).filter(_.nonEmpty)))
      case "restore"                       => Some(Restore(Option(arg).filter(_.nonEmpty)))
      case "manifest" if arg.nonEmpty      => Some(ShowManifest(arg))
      case "reload"                        => Some(Reload)

      case "limit-media" =>
        arg.split("\\s+").filter(_.nonEmpty).toList match {
          case n :: size :: Nil =>
            for {
              number <- Utils.parsePositiveInt(n)
              limit  <- Utils.parseSizeOption(size)
            } yield LimitMedia(number, limit)
          case _ => None
        }

      case _ => None
    }
  }
}