package com.adamnfish.aoc

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

class CommandTest extends AnyFreeSpec with Matchers:
  "parse" - {
    "parses a valid command" in {
      Command.parse("1 2 example") shouldBe Right(
        Command(1, Part.Two, "example")
      )
    }

    "tolerates extra whitespace" in {
      Command.parse("  12   1  input ") shouldBe Right(
        Command(12, Part.One, "input")
      )
    }

    "rejects a non-numeric day" in {
      Command.parse("one 1 example").isLeft shouldBe true
    }

    "rejects a part other than 1 or 2" in {
      Command.parse("1 3 example").isLeft shouldBe true
    }

    "rejects the wrong number of arguments" in {
      Command.parse("1 1").isLeft shouldBe true
    }
  }
