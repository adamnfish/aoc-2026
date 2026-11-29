package com.adamnfish.aoc

enum Part(val number: Int):
  case One extends Part(1)
  case Two extends Part(2)

case class Command(day: Int, part: Part, file: String)

object Command:
  val usage = "usage: <day> <part> <file>, e.g. `1 1 example`"

  def parse(line: String): Either[String, Command] =
    line.trim.split("\\s+").toList match
      case List(dayStr, partStr, file) =>
        for
          day <- dayStr.toIntOption.toRight(s"invalid day: $dayStr")
          part <- partStr match
            case "1"   => Right(Part.One)
            case "2"   => Right(Part.Two)
            case other => Left(s"invalid part (expected 1 or 2): $other")
        yield Command(day, part, file)
      case _ =>
        Left(usage)
