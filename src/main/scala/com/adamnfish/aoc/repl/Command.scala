package com.adamnfish.aoc.repl
import com.adamnfish.aoc.repl.{Command, Part}

enum Part(val number: Int):
  case One extends Part(1)
  case Two extends Part(2)

enum Command:
  case Solve(day: Int, part: Part, file: String)
  case Load(day: Int)
  case Replay
  case Help

  /** Saves the adventofcode.com session cookie, for fetching inputs. */
  case SaveSession(token: String)

  /** A performance check of the given solve, or of the previous command. */
  case Perf(target: Option[Solve])

object Command:
  /** A command's names: a one-character short name and a long one. */
  case class Names(short: String, long: String):
    def unapply(word: String): Boolean = word == short || word == long
    override def toString: String = s"$short, $long"

  val repeat = Names("r", "repeat")
  val perf = Names("p", "perf")
  val load = Names("l", "load")
  val session = Names("s", "session")
  val help = Names("h", "help")
  val quit = Names("q", "quit")

  /** Lines that end the REPL. These aren't parsed as commands. */
  val quitLines: Set[String] = Set(quit.short, quit.long, "exit", ":q")

  /** Each command's syntax and what it does, for the REPL's help. */
  val usage: List[(String, String)] = List(
    "<day> <part> <file>" -> "run a solution, e.g. `1 1 example`",
    s"$repeat" -> "repeat the last command",
    s"$perf [<day> <part> <file>]" -> "check the performance of a solution (default: the last one)",
    s"$load <day>" -> "fetch a day's puzzle input",
    s"$session <cookie>" -> "save your adventofcode.com session cookie, for `load`",
    s"$help" -> "list these commands",
    s"$quit" -> "exit"
  )

  def parse(line: String): Either[String, Command] =
    line.trim.split("\\s+").toList match
      case List(repeat()) =>
        Right(Replay)
      case List(help()) =>
        Right(Help)
      case List(session(), token) =>
        Right(SaveSession(token.stripPrefix("session=")))
      case List(load(), dayStr) =>
        parseDay(dayStr).map(Load(_))
      case List(perf()) =>
        Right(Perf(None))
      case List(perf(), dayStr, partStr, file) =>
        parseSolve(dayStr, partStr, file).map(solve => Perf(Some(solve)))
      case List(dayStr, partStr, file) =>
        parseSolve(dayStr, partStr, file)
      case _ =>
        Left(
          s"unrecognised command `${line.trim}` (type `help` to list commands)"
        )

  private def parseSolve(
      dayStr: String,
      partStr: String,
      file: String
  ): Either[String, Solve] =
    for
      day <- parseDay(dayStr)
      part <- partStr match
        case "1"   => Right(Part.One)
        case "2"   => Right(Part.Two)
        case other => Left(s"invalid part (expected 1 or 2): $other")
    yield Solve(day, part, file)

  private def parseDay(dayStr: String): Either[String, Int] =
    dayStr.toIntOption.toRight(s"invalid day: $dayStr")
