package com.adamnfish.aoc.days

import com.adamnfish.aoc.Day

import scala.annotation.tailrec

object Day02 extends Day:
  /** Run through the input with a sliding (current, next), summing the distance
    * between each.
    */
  def part1(input: String): String = {
    val start = ('r' :: input.trim.toList)
    start
      .sliding(2)
      .map {
        case List(c1, c2) =>
          distanceBetween(Colour.fromChar(c1), Colour.fromChar(c2))
        case unexpected =>
          throw new RuntimeException(
            s"Couldn't get distance between: $unexpected"
          )
      }
      .sum
      .toString
  }

  def distanceBetween(c1: Colour, c2: Colour): Int = {
    if (c1 == c2) 6
    else {
      val idx1 = c1.index
      val idx2 = c2.index
      math.floorMod(idx2 - idx1, 6)
    }
  }

  /** The longest path will have all the colours of the same type grouped
    * together, with groups arranged as far apart as possible.
    *
    * We only need to arrange the available colours for maximum distance, and
    * then add the switching distances to chunks of distance for each colour
    * block.
    */
  def part2(input: String): String = {
    @tailrec
    def loop(
        distance: Int,
        currentColour: Colour,
        remainingColours: Map[Colour, Int]
    ): Int = {
      if (remainingColours.isEmpty) {
        distance
      } else {
        val (nextColour, switchDistance) =
          longestRemainingColour(currentColour, remainingColours.keys.toSeq)
        val distanceFromNextColourRepetition =
          (remainingColours(nextColour) - 1) * 6
        val newDistance =
          distance + switchDistance + distanceFromNextColourRepetition
        loop(newDistance, nextColour, remainingColours.removed(nextColour))
      }
    }
    loop(0, Colour.Red, countColours(input)).toString
  }

  /** Because we'll just run all matching colour next to each other (at 6
    * distance), we only need their counts.
    */
  def countColours(input: String): Map[Colour, Int] =
    input.trim.toList
      // each colour instance is assigned `1`, these are summed
      .groupMapReduce(identity)(Function.const(1))(_ + _)
      .map { case (c, count) =>
        Colour.fromChar(c) -> count
      }

  /** Choose the colour furthest from our current location (and give the
    * distance to it)
    */
  def longestRemainingColour(
      current: Colour,
      remaining: Seq[Colour]
  ): (Colour, Int) =
    remaining
      .map(c => (c, distanceBetween(current, c)))
      .maxBy(_._2)

  /** Using raw Chars would fine, but there's nothing slow in this solution and
    * an enum adds clarity to the type signatures and pushes "unexpected char"
    * checks to one place.
    */
  enum Colour(val index: Int):
    case Red extends Colour(0)
    case Orange extends Colour(1)
    case Yellow extends Colour(2)
    case Green extends Colour(3)
    case Blue extends Colour(4)
    case Violet extends Colour(5)
  object Colour:
    def fromChar(c: Char): Colour =
      c match {
        case 'r' => Colour.Red
        case 'o' => Colour.Orange
        case 'y' => Colour.Yellow
        case 'g' => Colour.Green
        case 'b' => Colour.Blue
        case 'v' => Colour.Violet
        case c   => throw new RuntimeException(s"Unexpected colour '$c'")
      }
