package com.adamnfish.aoc.days

import com.adamnfish.aoc.Day
import com.adamnfish.aoc.Utils.Coord

object Day07 extends Day:
  def part1(input: String): String =
    val instructions = Parser.parseInput(input)
    val result = reduceLocationTree(ID("SHOVEL"), instructions)
    s"${result.row},${result.col}"

  def part2(input: String): String = ???

  def reduceLocationTree(root: ID, instructions: Map[ID, Instruction]): Coord = {
    def loop(instruction: Instruction): Coord = {
      instruction match {
        case Instruction.At(c) =>
          c
        case Instruction.From(delta, id) =>
          loop(instructions(id)) + delta
        case Instruction.Between(id1, id2) =>
          Coord.halfwayBetween(loop(instructions(id1)), loop(instructions(id2)))
      }
    }
    loop(instructions(root))
  }

  case class ID(id: String)
  enum Instruction:
    case At(c: Coord)
    case From(delta: Coord, id: ID)
    case Between(id1: ID, id2: ID)

  object Parser:
    import fastparse.*, NoWhitespace.*

    def parseInput(input: String): Map[ID, Instruction] =
      input.trim.linesIterator
        .map(_.trim)
        .filter(_.nonEmpty)
        .map(parseInputLine)
        .toMap

    def parseInputLine(line: String): (ID, Instruction) =
      parse(line.trim, lineParser(using _)) match
        case failure: Parsed.Failure =>
          throw new RuntimeException(
            s"Failed to parse input: ${failure.trace().longMsg}"
          )
        case Parsed.Success(line, _) =>
          line

    def lineParser[$: P]: P[(ID, Instruction)] =
      P(
        Start ~ (idParser ~ " is " ~ (atParser | fromParser | betweenParser)) ~ End
      )

    def idParser[$: P]: P[ID] =
      P(CharIn("A-Z").rep(1).!).map(ID(_))

    def atParser[$: P]: P[Instruction.At] =
      P("at " ~ signedCoordParser)
        .map(Instruction.At(_))

    def fromParser[$: P]: P[Instruction.From] =
      P(signedCoordParser ~ " from " ~ idParser)
        .map(Instruction.From(_, _))

    def betweenParser[$: P]: P[Instruction.Between] =
      P("between " ~ idParser ~ " and " ~ idParser)
        .map(Instruction.Between(_, _))

    def signedCoordParser[$: P]: P[Coord] =
      P(signedIntParser ~ "," ~ signedIntParser)
        .map(Coord(_, _))

    def signedIntParser[$: P]: P[Int] =
      P((("+" | "-").? ~ CharIn("0-9").rep(1)).!).map(_.toInt)
