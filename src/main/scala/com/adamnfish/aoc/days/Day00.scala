package com.adamnfish.aoc.days

import com.adamnfish.aoc.Day

/** Demo puzzle: the input has one integer per line. */
object Day00 extends Day:
  def part1(input: String): String =
    numbers(input).sum.toString

  // Fails on purpose, to demonstrate how the REPL reports errors
  def part2(input: String): String =
    throw RuntimeException("Testing failure")

  private def numbers(input: String): List[Int] =
    input.linesIterator.map(_.trim).filter(_.nonEmpty).map(_.toInt).toList
