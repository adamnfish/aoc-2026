package com.adamnfish.aoc

enum Part(val number: Int):
  case One extends Part(1)
  case Two extends Part(2)

enum Command:
  case Solve(day: Int, part: Part, file: String)
  case Load(day: Int)
  case Replay
  case Help

  /** A performance check of the given solve, or of the previous command. */
  case Perf(target: Option[Solve])

object Command:
  /** Each command's syntax and what it does, for the REPL's help. */
  val usage: List[(String, String)] = List(
    "<day> <part> <file>" -> "run a solution, e.g. `1 1 example`",
    "r" -> "repeat the last command",
    "p [<day> <part> <file>]" -> "check the performance of a solution (default: the last one)",
    "load <day>" -> "fetch a day's puzzle input",
    "help" -> "list these commands",
    "quit" -> "exit"
  )

  def parse(line: String): Either[String, Command] =
    line.trim.split("\\s+").toList match
      case List("r") =>
        Right(Replay)
      case List("help") =>
        Right(Help)
      case List("load", dayStr) =>
        parseDay(dayStr).map(Load(_))
      case List("p") =>
        Right(Perf(None))
      case List("p", dayStr, partStr, file) =>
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
