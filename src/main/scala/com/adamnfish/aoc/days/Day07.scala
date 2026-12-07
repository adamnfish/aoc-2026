package com.adamnfish.aoc.days

import com.adamnfish.aoc.Day
import com.adamnfish.aoc.Utils.Coord

object Day07 extends Day:
  def part1(input: String): String =
    val instructions = Parser.parseInput(input)
    val tree = assembleLocationTree(ID("SHOVEL"), instructions)
    val result = reduceLocationTree(tree)
    s"${result.row},${result.col}"

  def part2(input: String): String = ???

  def assembleLocationTree(root: ID, instructions: Map[ID, Instruction]): LocationTree = {
    def loop(instruction: Instruction): LocationTree = {
      instruction match {
        case Instruction.At(c) =>
          LocationTree.At(c)
        case Instruction.From(id, delta) =>
          LocationTree.From(loop(instructions(id)), delta)
        case Instruction.Between(id1, id2) =>
          LocationTree.Between(loop(instructions(id1)), loop(instructions(id2)))
      }
    }
    loop(instructions(root))
  }

  def reduceLocationTree(tree: LocationTree): Coord =
    def loop(subtree: LocationTree): Coord = {
      subtree match {
        case LocationTree.At(c) =>
          c
        case LocationTree.From(subtree, delta) =>
          loop(subtree) + delta
        case LocationTree.Between(subtree1, subtree2) =>
          Coord.halfwayBetween(loop(subtree1), loop(subtree2))
      }
    }
    loop(tree)

  enum LocationTree:
    case At(c: Coord)
    case From(subtree: LocationTree, delta: Coord)
    case Between(subtree1: LocationTree, subtree2: LocationTree)

  case class ID(id: String)
  enum Instruction:
    case At(c: Coord)
    case From(id: ID, delta: Coord)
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
        Start ~ (idParser ~ " is " ~ instructionParser) ~ End
      )

    def instructionParser[$: P]: P[Instruction] = {
      P(
        atParser | fromParser | betweenParser
      )
    }

    def idParser[$: P]: P[ID] =
      P(CharIn("A-Z").rep(1).!).map(ID(_))

    def atParser[$: P]: P[Instruction.At] =
      P("at " ~ signedCoordParser)
        .map(Instruction.At(_))

    def fromParser[$: P]: P[Instruction.From] =
      P(signedCoordParser ~ " from " ~ idParser)
        .map { case (coord, id) => Instruction.From(id, coord) }

    def betweenParser[$: P]: P[Instruction.Between] =
      P("between " ~ idParser ~ " and " ~ idParser)
        .map(Instruction.Between(_, _))

    def signedCoordParser[$: P]: P[Coord] =
      P(signedIntParser ~ "," ~ signedIntParser)
        .map(Coord(_, _))

    def signedIntParser[$: P]: P[Int] =
      P((("+" | "-").? ~ CharIn("0-9").rep(1)).!).map(_.toInt)
