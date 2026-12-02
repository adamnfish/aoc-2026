package com.adamnfish.aoc.days

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import com.adamnfish.aoc.days.Day02.*

class Day02Test extends AnyFreeSpec with Matchers:
  "part1" - {
    "solves the examples" - {
      "main example" in {
        part1("obbvb") shouldEqual "16"
      }

      "example 1" in {
        part1("roygbv") shouldEqual "11"
      }

      "example 2" in {
        part1("vbgyor") shouldEqual "30"
      }

      "example 3" in {
        part1("vvvvvv") shouldEqual "35"
      }
    }
  }

  "part2" - {
    "solves the examples" - {
      "main example" in {
        part2("rybryb") shouldEqual "32"
      }

      "example 1" in {
        part2("vrvbvg") shouldEqual "33"
      }

      "example 2" in {
        part2("groovyyoyo") shouldEqual "55"
      }

      "example 3" in {
        part2("roygbvroygbvroygbv") shouldEqual "103"
      }
    }
  }
