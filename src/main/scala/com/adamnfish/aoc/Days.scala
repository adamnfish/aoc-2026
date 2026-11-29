package com.adamnfish.aoc

import cats.effect.IO
import com.adamnfish.aoc.days.*
import fs2.io.file.Path

/** A day's solution. Each part receives the path of the selected input file and
  * is responsible for reading and parsing it.
  */
trait Day:
  def part1(input: Path): IO[String]
  def part2(input: Path): IO[String]

  final def solve(part: Part, input: Path): IO[String] =
    part match
      case Part.One => part1(input)
      case Part.Two => part2(input)

object Days:
  val all: Map[Int, Day] = Map(
    0 -> Day00, // Fake day for testing the framework
    1 -> Day01
  )
