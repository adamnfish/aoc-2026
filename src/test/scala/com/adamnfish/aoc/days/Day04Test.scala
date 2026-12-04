package com.adamnfish.aoc.days

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import com.adamnfish.aoc.days.Day04.*

class Day04Test extends AnyFreeSpec with Matchers:
  "part1" - {
    "solves the example" in {
      val input =
        """rgbrgbrgbr
          |?rv
          |o??v???y
          |??bg?v??
          |??b?????
          |???""".stripMargin
      part1(input) shouldEqual "16"
    }
  }

  "instructionsLength" - {
    "example line 1" in {
      instructionsLength("rgbrgbrgbr".map(Colour.fromChar)) shouldEqual 3
    }

    "example line 2" in {
      instructionsLength("?rv".map(Colour.fromChar)) shouldEqual 2
    }

    "example line 3" in {
      instructionsLength("o??v???y".map(Colour.fromChar)) shouldEqual 5
    }

    "example line 4" in {
      instructionsLength("??bg?v??".map(Colour.fromChar)) shouldEqual 4
    }

    "example line 5" in {
      instructionsLength("??b?????".map(Colour.fromChar)) shouldEqual 1
    }

    "example line 6" in {
      instructionsLength("???".map(Colour.fromChar)) shouldEqual 1
    }
  }
