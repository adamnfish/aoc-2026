package com.adamnfish.aoc.days

import cats.*
import cats.data.*
import cats.syntax.all.*
import com.adamnfish.aoc.Day
import com.adamnfish.aoc.Utils.Coord
import com.adamnfish.aoc.days.Day07.IndirectInstruction.ReverseBetween
import com.adamnfish.aoc.days.Day07.Instruction.{At, From}

import scala.annotation.tailrec

object Day07 extends Day:
  def part1(input: String): String =
    val instructions = Parser.parseInput(input)
    val result = findTargetId(
      ID("SHOVEL"),
      instructions
    )
    s"${result.row},${result.col}"

  def part2(input: String): String =
    val instructions = Parser.parseInput(input)
    val result = findTargetId(
      ID("X"),
      instructions
    )
    s"${result.row},${result.col}"

  /** A new approach for part2. Instead of being clever and building the tree
    * from the answer, we brute force it from what is knowable.
    */
  def findTargetId(
      targetID: ID,
      allInstructions: Map[ID, Seq[Instruction]]
  ): Coord = {
    @tailrec
    def loop(accFixed: Map[ID, Coord]): Coord = {
      val newlyResolved = allInstructions
        .flatMap { case (id, instructions) =>
          instructions
            // It turns out we need to consider multiple instructions at once!
            // We don't have enough information when looking one-by-one like this.
            // We could start by looking for Betweens where only one coord is known
            //    in this case, if the other two depend on each other it might be resolvable
            .flatMap {
              case Instruction.At(coord) =>
                Some((id, coord))
              case Instruction.From(delta, other) =>
                // simple resolution of `id` first, if `other` is fixed
                accFixed
                  .get(other)
                  .map(coord => (id, coord + delta))
                  // we can also do "reverse resolution" to fill in `other` if the ID is already fixed
                  .orElse {
                    accFixed.get(id).map(coord => (other, coord - delta))
                  }
              case Instruction.Between(other1, other2) =>
                // simple resolution of `id` first, if both `other` coords are fixed
                (accFixed.get(other1), accFixed.get(other2))
                  .mapN { case (c1, c2) =>
                    (id, Coord.halfwayBetween(c1, c2))
                  }
                  .orElse {
                    // we can also do "reverse resolution" of one of the `other` coords if we know `id` and one coord
                    (
                      accFixed.get(id),
                      accFixed
                        .get(other1)
                        .map((other2, _))
                        .orElse(accFixed.get(other2).map((other1, _)))
                    ).mapN { case (idCoord, (missingId, otherCoord)) =>
                      (missingId, idCoord.scaleUp(2) - otherCoord)
                    }
                  }
                  .orElse {
                    // unblock!?!
                    // we need to look for Betweens where one point is known, and the other two are in a From relationship
                    // this From gives a relative position, the Between can provide the absolute reference.
                    // this could be nested though, with chains of betweens that end up resolving to relatively positioned IDs
                    // the From relationship can also be indirect, if there's a cycle of relatively positioned IDs
                    None
                  }
            }
            .filterNot { case (newId, _) => accFixed.contains(newId) }
        }
      if (newlyResolved.isEmpty) {
        println(accFixed)
        throw new RuntimeException(
          s"Failed to resolve any new IDs this round, we're likely stuck at ${accFixed.size} IDs"
        )
      } else
        newlyResolved.get(targetID) match
          case Some(answer) => answer
          case None         => loop(accFixed ++ newlyResolved)
    }
    loop(Map.empty)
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

    def parseInput(input: String): Map[ID, Seq[Instruction]] =
      input.trim.linesIterator
        .map(_.trim)
        .filter(_.nonEmpty)
        .map(parseInputLine)
        .toSeq
        .groupMap(_._1)(_._2)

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
