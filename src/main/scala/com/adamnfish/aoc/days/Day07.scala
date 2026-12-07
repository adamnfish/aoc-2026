package com.adamnfish.aoc.days

import cats.*
import cats.data.*
import cats.syntax.all.*
import com.adamnfish.aoc.Day
import com.adamnfish.aoc.Utils.Coord
import com.adamnfish.aoc.days.Day07.IndirectInstruction.ReverseBetween

object Day07 extends Day:
  def part1(input: String): String =
    val instructions = Parser.parseInput(input)
    val result =
      reduceLocationTree(
        ID("SHOVEL"),
        instructions
      ).value // resolves the Eval to get the answer in a stack-safe way
    s"${result.row},${result.col}"

  def part2(input: String): String =
    val instructions = Parser.parseInput(input)
    val result =
      reduceLocationTree(
        ID("X"),
        instructions
      ).value // resolves the Eval to get the answer in a stack-safe way
    s"${result.row},${result.col}"

  /** Walks the tree of locations from the root ID (shovel) to fully resolve its
    * position.
    *
    * As a learning exercise, this version uses Cats' Eval, which means this is
    * stack-safe.
    */
  def reduceLocationTree(
      root: ID,
      instructions: Map[ID, Instruction]
  ): Eval[Coord] = {
    def loop(
        instruction: Instruction,
        excluding: Set[ID]
    ): Eval[Coord] = {
      Eval.defer {
        instruction match {
          case Instruction.At(c) =>
            Eval.now(c)
          case Instruction.From(delta, id) =>
            lookup(id, excluding).map(_ + delta)
          case Instruction.Between(id1, id2) =>
            (
              lookup(id1, excluding),
              lookup(id2, excluding)
            ).mapN(Coord.halfwayBetween)
        }
      }
    }

    def resolveIndirectReference(
        targetId: ID,
        excluding: Set[ID]
    ): Eval[Coord] = {
      Eval.defer {
        instructions.collectFirst {
          case (base, Instruction.From(delta, id))
              if id == targetId && excluding.intersect(Set(base)).isEmpty =>
            val exclusions = excluding + targetId + base
            resolveIndirectReference(base, exclusions).map(_ - delta)

          case (base, Instruction.Between(id1: ID, id2: ID))
              if (id1 == targetId || id2 == targetId) && excluding
                .intersect(Set(base, id1, id2) - targetId)
                .isEmpty =>
            val (id, other) =
              if (id1 == targetId) (id1, id2)
              else (id2, id1)
            val exclusions = excluding + targetId + base
            (
              resolveIndirectReference(base, exclusions),
              lookup(other, exclusions)
            ).mapN { (baseCoord, otherCoord) =>
              baseCoord.scaleUp(2) - otherCoord
            }
        }.get
      }
    }

    /** the shared logic for deciding whether to look up an ID directly or
      * indirectly.
      */
    def lookup(id: ID, excluding: Set[ID]): Eval[Coord] = {
      if (excluding.contains(id)) {
        // we can't look it up directly if we've already tried that
        throw new RuntimeException("Look, we're probably in trouble here.")
      } else {
        // try looking directly, and fall back to searching other instructions for clues
        instructions
          .get(id)
          .map(loop(_, excluding + id))
          .getOrElse {
            // need to find the location of our missing ID via an indirect reference
            resolveIndirectReference(id, excluding)
          }
      }
    }

    lookup(root, Set.empty)
  }

  case class ID(id: String)
  enum Instruction:
    case At(c: Coord)
    case From(delta: Coord, id: ID)
    case Between(id1: ID, id2: ID)

  enum IndirectInstruction:
    case ReverseFrom(otherId: ID, delta: Coord)
    case ReverseBetween(middle: ID, other: ID)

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
