package com.adamnfish.aoc.days

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import com.adamnfish.aoc.days.Day05.*

class Day05Test extends AnyFreeSpec with Matchers:
  "part1" - {
    "solves the example" in {
      val input =
        """[9] [*9] [/2] [1->9] [oct] [bksp]""".stripMargin
      part1(input) shouldEqual "4268"
    }
  }

  "part2" - {
    "solves the example" in {
      val input =
        """[9] [*9] [/2] [1->9] [oct] [bksp]""".stripMargin
      part2(input) shouldEqual "35332647"
    }
  }

  "Parser" - {
    import Operation.*

    "parses an append operation" in {
      Parser.parseLine("[7]") shouldEqual Seq(Append(7))
    }

    "parses a multi-digit append operation" in {
      Parser.parseLine("[123]") shouldEqual Seq(Append(123))
    }

    "parses a multiply operation" in {
      Parser.parseLine("[*3]") shouldEqual Seq(Multiply(3))
    }

    "parses a divide operation" in {
      Parser.parseLine("[/4]") shouldEqual Seq(Divide(4))
    }

    "parses a replace operation" in {
      Parser.parseLine("[12->34]") shouldEqual Seq(Replace(12, 34))
    }

    "parses an octal operation" in {
      Parser.parseLine("[oct]") shouldEqual Seq(Octal)
    }

    "parses a backspace operation" in {
      Parser.parseLine("[bksp]") shouldEqual Seq(Backspace)
    }

    "parses a space-separated sequence of operations" in {
      Parser.parseLine("[5] [*2] [1->9] [oct] [/3] [bksp]") shouldEqual Seq(
        Append(5),
        Multiply(2),
        Replace(1, 9),
        Octal,
        Divide(3),
        Backspace
      )
    }

    "ignores a trailing newline" in {
      Parser.parseLine("[5] [*2]\n") shouldEqual Seq(Append(5), Multiply(2))
    }

    "fails on an unknown operation" in {
      a[RuntimeException] should be thrownBy Parser.parseLine("[foo]")
    }

    "fails on an unclosed bracket" in {
      a[RuntimeException] should be thrownBy Parser.parseLine("[*3")
    }
  }

  "evaluate1" - {
    import Operation.*

    "append" - {
      "replaces a displayed 0 with the appended number" in {
        evaluate1(0, Append(3)) shouldEqual 3
      }

      "appends the number to the displayed value" in {
        evaluate1(3, Append(3)) shouldEqual 33
      }
    }

    "multiply" - {
      "leaves 0 as 0" in {
        evaluate1(0, Multiply(11)) shouldEqual 0
      }

      "multiplies the displayed value" in {
        evaluate1(123, Multiply(11)) shouldEqual 1353
      }
    }

    "divide" - {
      "divides the displayed value, rounding down" in {
        evaluate1(118, Divide(7)) shouldEqual 16
      }

      "rounds down again when pressed a second time" in {
        evaluate1(16, Divide(7)) shouldEqual 2
      }
    }

    "replace" - {
      "replaces every instance of the digit" in {
        evaluate1(101, Replace(1, 8)) shouldEqual 808
      }

      "replaces a displayed 0" in {
        evaluate1(0, Replace(0, 8)) shouldEqual 8
      }
    }

    "octal" - {
      "replaces the value with the digits of its octal representation" in {
        evaluate1(123, Octal) shouldEqual 173
      }

      "applies again to the result of a previous press" in {
        evaluate1(173, Octal) shouldEqual 255
      }
    }

    "backspace" - {
      "removes the rightmost digit" in {
        evaluate1(26, Backspace) shouldEqual 2
      }

      "changes a single digit to 0" in {
        evaluate1(2, Backspace) shouldEqual 0
      }

      "leaves 0 as 0" in {
        evaluate1(0, Backspace) shouldEqual 0
      }
    }
  }

  "evaluate2" - {
    import Operation.*

    "append" - {
      "replaces a displayed 0 with the appended number" in {
        evaluate2(0, Append(3)) shouldEqual 3
      }

      "appends the number to the displayed value" in {
        evaluate2(3, Append(3)) shouldEqual 33
      }

      "allows a result of exactly 4 digits" in {
        evaluate2(999, Append(9)) shouldEqual 9999
      }

      "leaves the value unchanged when the result would exceed 4 digits" in {
        evaluate2(1234, Append(5)) shouldEqual 1234
      }

      "leaves the value unchanged when a multi-digit append would exceed 4 digits" in {
        evaluate2(99, Append(123)) shouldEqual 99
      }
    }

    "multiply" - {
      "leaves 0 as 0" in {
        evaluate2(0, Multiply(11)) shouldEqual 0
      }

      "multiplies the displayed value" in {
        evaluate2(123, Multiply(11)) shouldEqual 1353
      }

      "allows a result of exactly 4 digits" in {
        evaluate2(4999, Multiply(2)) shouldEqual 9998
      }

      "leaves the value unchanged when the result would exceed 4 digits" in {
        evaluate2(5000, Multiply(2)) shouldEqual 5000
      }
    }

    "divide" - {
      "divides the displayed value, rounding down" in {
        evaluate2(118, Divide(7)) shouldEqual 16
      }

      "rounds down again when pressed a second time" in {
        evaluate2(16, Divide(7)) shouldEqual 2
      }
    }

    "replace" - {
      "replaces every instance of the digit" in {
        evaluate2(101, Replace(1, 8)) shouldEqual 808
      }

      "replaces a displayed 0" in {
        evaluate2(0, Replace(0, 8)) shouldEqual 8
      }
    }

    "octal" - {
      "replaces the value with the digits of its octal representation" in {
        evaluate2(123, Octal) shouldEqual 173
      }

      "applies again to the result of a previous press" in {
        evaluate2(173, Octal) shouldEqual 255
      }

      "allows a result of exactly 4 digits" in {
        evaluate2(4095, Octal) shouldEqual 7777
      }

      "leaves the value unchanged when the result would exceed 4 digits" in {
        evaluate2(4096, Octal) shouldEqual 4096
      }
    }

    "backspace" - {
      "removes the rightmost digit" in {
        evaluate2(26, Backspace) shouldEqual 2
      }

      "changes a single digit to 0" in {
        evaluate2(2, Backspace) shouldEqual 0
      }

      "leaves 0 as 0" in {
        evaluate2(0, Backspace) shouldEqual 0
      }
    }
  }
