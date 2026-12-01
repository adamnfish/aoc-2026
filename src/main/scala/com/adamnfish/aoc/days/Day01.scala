package com.adamnfish.aoc.days

import cats.effect.IO
import com.adamnfish.aoc.Day
import fs2.io.file.{Files, Path}

object Day01 extends Day {
  // increment on each line
  private def forEachId(
      counts: Map[String, Long],
      id: String
  ): Map[String, Long] =
    counts.updated(id, counts.getOrElse(id, 0L) + 1)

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

  private def common(input: Path, freq: Freq): IO[String] =
    Files[IO]
      .readUtf8Lines(input) // get the input data line by line
      .map(_.trim) // strip whitespace
      .filter(_.nonEmpty) // and empty lines
      .fold(Map.empty)(forEachId) // run our accumulation logic for each ID
      .compile
      .lastOrError
      .map(calculateAnswer(freq)) // use the resulting counts to get our answer

  // the product of the three most common IDs
  def part1(input: Path): IO[String] =
    common(input, Freq.Most)

  // the product of the three least common IDs
  def part2(input: Path): IO[String] =
    common(input, Freq.Least)

  private enum Freq:
    case Most
    case Least

  // My first idea was to skip repeated traversals with a "running total".
  // This is more complicated, and no faster!
  // We end up doing a bunch of extra work at each step, which offsets the saving at the end.
  // It looks like the puzzle input thought of this. It creates lots of "ties" that makes this incremental work more difficult.

  private case class RunningAcc(
      counts: Map[String, Long],
      winning: Map[String, Long],
      threshold: Long
  )

  private object RunningAcc:
    val empty = RunningAcc(Map.empty, Map.empty, 0L)

  /** Keeps track of the counts at each step, and maintains a running "top 3"
    * (or more, with ties) so we don't have to go back over the entire
    * datastructure to find the top 3 at the end.
    *
    * Is this any better than the simple approach though?!
    */
  private def runningStepLogic(acc: RunningAcc, line: String): RunningAcc =
    val newLineCount = acc.counts.getOrElse(line, 0L) + 1
    val newCounts = acc.counts.updated(line, newLineCount)
    if (acc.winning.size >= 3 && newLineCount < acc.threshold) {
      // no need to update winners
      acc.copy(counts = newCounts)
    } else {
      // need to insert this winner, evict anything that has been overtaken, and update the threshold
      // ties mean there may be more than three winners now (and may be no evictions)
      val enlargedWinning = acc.winning.updated(line, newLineCount)
      val newThreshold = enlargedWinning.values.toList
        .sorted(using Ordering[Long].reverse)
        // only the top three IDs (and any ties) are eligible for "winning"
        .take(3)
        .lastOption
        .getOrElse(0L)
      val newWinning = enlargedWinning
        .filter { case (_, count) => count >= newThreshold }
      RunningAcc(newCounts, newWinning, newThreshold)
    }
}
