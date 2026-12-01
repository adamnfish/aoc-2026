package com.adamnfish.aoc.days

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

class Day01Test extends AnyFreeSpec with Matchers:
  // counts: 2 → 5, 3 → 4, 5 → 3, 7 → 2, 11 → 1
  val example =
    """2
      |3
      |  5
      |2
      |7
      |
      |11
      |3
      |2
      |5
      |7
      |3
      |2
      |5
      |3
      |2
      |""".stripMargin

  "part1 multiplies the three most common IDs" in {
    Day01.part1(example) shouldBe "30"
  }

  "part2 multiplies the three least common IDs" in {
    Day01.part2(example) shouldBe "385"
  }
