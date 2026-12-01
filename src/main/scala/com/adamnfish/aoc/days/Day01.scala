package com.adamnfish.aoc.days

import com.adamnfish.aoc.Day

object Day01 extends Day {
  // finds the (most/least) common three IDs, and multiplies them
  private def calculateAnswer(freq: Freq)(counts: Map[String, Long]): String = {
    val ordering = freq match {
      case Freq.Most  => Ordering[Long].reverse
      case Freq.Least => Ordering[Long]
    }
    counts.toList
      .sortBy(_._2)(using ordering) // sorts by the count
      .take(3) // takes the best three
      .map(_._1.toLong) // fetch the ID (as a Long)
      .product // multiplies them
      .toString
  }

  private def common(input: String, freq: Freq): String =
    val counts = input.linesIterator
      .map(_.trim) // strip whitespace
      .filter(_.nonEmpty) // and empty lines
      .toList
      // each ID is assigned `1L`, these are summed
      .groupMapReduce(identity)(Function.const(1L))(_ + _)
    calculateAnswer(freq)(counts)

  // the product of the three most common IDs
  def part1(input: String): String =
    common(input, Freq.Most)

  // the product of the three least common IDs
  def part2(input: String): String =
    common(input, Freq.Least)

  private enum Freq:
    case Most
    case Least
}
