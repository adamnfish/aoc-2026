package com.adamnfish.aoc.days

import cats.effect.IO
import com.adamnfish.aoc.Day
import fs2.Stream
import fs2.io.file.{Files, Path}

/** Demo puzzle: the input has one integer per line. */
object Day00 extends Day:
  def part1(input: Path): IO[String] =
    numbers(input).compile.foldMonoid
      .map(_.toString)

  def part2(input: Path): IO[String] =
//    numbers(input)
//      .filter(_ % 2 != 0)
//      .compile
//      .foldMonoid
//      .map(_.toString)
    IO.raiseError(RuntimeException("Testing failure"))

  private def numbers(input: Path): Stream[IO, Int] =
    Files[IO]
      .readUtf8Lines(input)
      .map(_.trim)
      .filter(_.nonEmpty)
      .map(_.toInt)
