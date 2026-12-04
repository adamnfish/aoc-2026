package com.adamnfish.aoc.days

import com.adamnfish.aoc.Day

import scala.annotation.tailrec

object Day04 extends Day:
  def part1(input: String): String =
    input.trim.linesIterator
      .map(line => instructionsLength(line.map(Colour.fromChar)))
      .sum
      .toString

  /** I guess sometimes you get lucky with part 2
    */
  def part2(input: String): String =
    part1(input.replace("\n", ""))

  /** Loop up through possible instruction lengths from 1, to see if it is
    * possible to print the whole barcode from that many instructions.
    */
  def instructionsLength(line: IndexedSeq[Colour]): Int = {
    @tailrec
    def loop(cycleLength: Int): Int = {
      if (cycleLength > line.length)
        throw new RuntimeException("No valid cycle found (empty line?)")
      else {
        val itMatches =
          (0 until cycleLength).forall(
            checkAllOccurrencesOf(_, cycleLength, line)
          )
        if (itMatches) {
          cycleLength
        } else {
          loop(cycleLength + 1)
        }
      }
    }
    loop(1)
  }

  /** Checks the instruction at this offset matches all future cycles.
    *
    * If we had a wild `?` in the initial pattern, we'll fix it the first time
    * we see a real colour at that location.
    */
  def checkAllOccurrencesOf(
      offset: Int,
      cycleLength: Int,
      line: IndexedSeq[Colour]
  ): Boolean =
    @tailrec
    def loop(cursor: Int, accExpected: Colour): Boolean =
      if (cursor >= line.length) true
      else {
        val colourToMatch = line(cursor)
        val matches = Colour.matches(colourToMatch, accExpected)
        if (matches && accExpected == Colour.Wild)
          // fix the colour we expect for the rest of the cycle
          loop(cursor + cycleLength, colourToMatch)
        else if (matches)
          loop(cursor + cycleLength, accExpected)
        else false
      }
    loop(offset, Colour.Wild)

  enum Colour:
    case Red, Orange, Yellow, Green, Blue, Violet, Wild
  object Colour:
    def fromChar(c: Char): Colour = {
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
    }
    def matches(c1: Colour, c2: Colour): Boolean = {
      if (c1 == Colour.Wild || c2 == Colour.Wild) true
      else c1 == c2
    }
