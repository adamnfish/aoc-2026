package com.adamnfish.aoc

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

class UtilsTest extends AnyFreeSpec with Matchers:
  "Coord" - {
    "addition" in {
      Utils.Coord(1, 2) + Utils.Coord(3, 4) shouldBe Utils.Coord(4, 6)
    }

    "subtraction" in {
      Utils.Coord(1, 2) - Utils.Coord(3, 4) shouldBe Utils.Coord(-2, -2)
    }

    "scaling down" in {
      Utils.Coord(10, 20).scaleDown(5) shouldBe Utils.Coord(2, 4)
    }

    "quarter turn rotation" - {
      "rotates a coordinate 90 degrees clockwise" in {
        Utils.Coord(1, 2).rotateQuarterTurnClockwise shouldBe Utils.Coord(2, -1)
      }

      "four rotations returns to the original coordinate" in {
        val c = Utils.Coord(1, 2)
        (1 to 4).foldLeft(c)((acc, _) => acc.rotateQuarterTurnClockwise) shouldBe c
      }
    }

    "halfway between two coordinates" in {
      Utils.Coord.halfwayBetween(Utils.Coord(0, 0), Utils.Coord(4, 6)) shouldBe
        Utils.Coord(2, 3)
    }
  }
