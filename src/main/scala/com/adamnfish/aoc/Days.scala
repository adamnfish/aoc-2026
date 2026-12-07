package com.adamnfish.aoc

import com.adamnfish.aoc.days.*
import com.adamnfish.aoc.repl.Part

/** A day's solution. Each part receives the raw contents of the selected input
  * file and is responsible for parsing it.
  */
trait Day:
  def part1(input: String): String
  def part2(input: String): String

  final def solve(part: Part, input: String): String =
    part match
      case Part.One => part1(input)
      case Part.Two => part2(input)

object Days:
  val all: Map[Int, Day] = Map(
    0 -> Day00, // Fake day for testing the framework
    1 -> Day01,
    2 -> Day02,
    3 -> Day03,
    4 -> Day04,
    5 -> Day05,
    6 -> Day06,
    7 -> Day07,
  )
