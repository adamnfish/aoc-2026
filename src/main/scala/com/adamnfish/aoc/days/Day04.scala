package com.adamnfish.aoc.days

import com.adamnfish.aoc.Day

import scala.annotation.tailrec

object Day04 extends Day:
  def part1(input: String): String =
    input.trim.linesIterator.map { line =>
      instructionsLength(line.map(Colour.fromChar))
    }.sum.toString

  def instructionsLength(line: Seq[Colour]): Int =
    val lineLength = line.length
    def loop(cycleLength: Int): Int = {
      if (cycleLength > lineLength)
        throw new RuntimeException("No valid cycle found")
      else
        val candidates = generateCandidates(cycleLength, line)
        if (candidates.exists(validateCandidate(_, line))) cycleLength
        else loop(cycleLength + 1)
    }

    loop(1)

  /** For fixed colours we get a single candidate, but where Wild `?` colours
    * are in the candidate, we need to check every possible colour in those wild
    * locations.
    */
  def generateCandidates(cycleLength: Int, line: Seq[Colour]): Seq[Candidate] = {
    val tmp = line
      .take(cycleLength)
      .zipWithIndex
      .foldLeft()
    ???
  }

  def validateCandidate(candidate: Candidate, line: Seq[Colour]): Boolean = {
    candidate.instructions.exists { case (instruction, offset) =>
      checkAllOccurrencesOf(instruction, offset, candidate.cycleLength, line)
    }
  }

  def checkAllOccurrencesOf(
      instruction: Colour,
      offset: Int,
      cycleLength: Int,
      line: Seq[Colour]
  ): Boolean =
    @tailrec
    def loop(cursor: Int): Boolean =
      if (cursor > cycleLength) true
      else if (line(cursor) == instruction) loop(cursor + cycleLength)
      else false
    loop(offset)

  def part2(input: String): String =
    ???

  case class Candidate(instructions: Seq[(Colour, Int)]):
    val cycleLength: Int = instructions.length

  enum Colour:
    case Red, Orange, Yellow, Green, Blue, Violet, Wild
  object Colour:
    def fromChar(c: Char): Colour =
      c match {
        case 'r' => Colour.Red
        case 'o' => Colour.Orange
        case 'y' => Colour.Yellow
        case 'g' => Colour.Green
        case 'b' => Colour.Blue
        case 'v' => Colour.Violet
        case '?' => Colour.Wild
        case c   => throw new RuntimeException(s"Unexpected colour '$c'")
      }
