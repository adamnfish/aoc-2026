package com.adamnfish.aoc

enum Part(val number: Int):
  case One extends Part(1)
  case Two extends Part(2)

enum Command:
  case Solve(day: Int, part: Part, file: String)
  case Load(day: Int)
  case Replay

object Command:
  val usage =
    "usage: <day> <part> <file> (e.g. `1 1 example`), `load <day>`, `r` to repeat the last command"

  def parse(line: String): Either[String, Command] =
    line.trim.split("\\s+").toList match
      case List("r") =>
        Right(Replay)
      case List("load", dayStr) =>
        parseDay(dayStr).map(Load(_))
      case List(dayStr, partStr, file) =>
        for
          day <- parseDay(dayStr)
          part <- partStr match
            case "1"   => Right(Part.One)
            case "2"   => Right(Part.Two)
            case other => Left(s"invalid part (expected 1 or 2): $other")
        yield Solve(day, part, file)
      case _ =>
        Left(usage)

  private def parseDay(dayStr: String): Either[String, Int] =
    dayStr.toIntOption.toRight(s"invalid day: $dayStr")
