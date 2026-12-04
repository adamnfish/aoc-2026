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

  "part2" - {
    "solves the example" in {
      val input =
        """rro??
          |?g
          |?g???
          |??r?????
          |??g?
          |??
          |yy?v?o
          |???v
          |b?g??
          |?y??v?or
          |????r?o
          |??
          |?????
          |?r??v?r""".stripMargin
      part2(input) shouldEqual "16"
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

  "checkAllOccurrencesOf" - {
    "returns true when the colour appears at every point in the cycle" in {
      val line = "rgbrgbrgbr".map(Colour.fromChar)
      checkAllOccurrencesOf(0, 3, line) shouldEqual true
    }

    "returns true for a colour at a later offset in the cycle" in {
      val line = "rgbrgbrgbr".map(Colour.fromChar)
      checkAllOccurrencesOf(2, 3, line) shouldEqual true
    }

    "returns false when a later occurrence does not match" in {
      val line = "rgbrgbrgyr".map(Colour.fromChar)
      checkAllOccurrencesOf(2, 3, line) shouldEqual false
    }

    "treats wild colours in the line as matching" in {
      val line = "r?b??brgb?".map(Colour.fromChar)
      checkAllOccurrencesOf(0, 3, line) shouldEqual true
    }

    "returns true when the cycle only fits once in the line" in {
      val line = "rgb".map(Colour.fromChar)
      checkAllOccurrencesOf(1, 3, line) shouldEqual true
    }

    "returns false when a wild first occurrence is followed by different colours" in {
      val line = "?rv".map(Colour.fromChar)
      checkAllOccurrencesOf(0, 1, line) shouldEqual false
    }
  }
