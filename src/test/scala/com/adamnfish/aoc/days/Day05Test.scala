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
    "solves the example" ignore {
      val input =
        """""".stripMargin
      part2(input) shouldEqual ""
    }
  }

  "Parser" - {
    import Operation.*

    def parsed(line: String): Seq[Operation] =
      Parser.parseLine(line) match
        case fastparse.Parsed.Success(ops, _) => ops
        case failure: fastparse.Parsed.Failure =>
          fail(s"Failed to parse '$line': ${failure.trace().longMsg}")

    "parses an append operation" in {
      parsed("[7]") shouldEqual Seq(Append(7))
    }

    "parses a multi-digit append operation" in {
      parsed("[123]") shouldEqual Seq(Append(123))
    }

    "parses a multiply operation" in {
      parsed("[*3]") shouldEqual Seq(Multiply(3))
    }

    "parses a divide operation" in {
      parsed("[/4]") shouldEqual Seq(Divide(4))
    }

    "parses a replace operation" in {
      parsed("[12->34]") shouldEqual Seq(Replace(12, 34))
    }

    "parses an octal operation" in {
      parsed("[oct]") shouldEqual Seq(Octal)
    }

    "parses a backspace operation" in {
      parsed("[bksp]") shouldEqual Seq(Backspace)
    }

    "parses a space-separated sequence of operations" in {
      parsed("[5] [*2] [1->9] [oct] [/3] [bksp]") shouldEqual Seq(
        Append(5),
        Multiply(2),
        Replace(1, 9),
        Octal,
        Divide(3),
        Backspace
      )
    }

    "fails on an unknown operation" in {
      Parser.parseLine("[foo]") shouldBe a[fastparse.Parsed.Failure]
    }

    "fails on an unclosed bracket" in {
      Parser.parseLine("[*3") shouldBe a[fastparse.Parsed.Failure]
    }
  }

  "evaluate" - {
    import Operation.*

    "append" - {
      "replaces a displayed 0 with the appended number" in {
        evaluate(0, Append(3)) shouldEqual 3
      }

      "appends the number to the displayed value" in {
        evaluate(3, Append(3)) shouldEqual 33
      }
    }

    "multiply" - {
      "leaves 0 as 0" in {
        evaluate(0, Multiply(11)) shouldEqual 0
      }

      "multiplies the displayed value" in {
        evaluate(123, Multiply(11)) shouldEqual 1353
      }
    }

    "divide" - {
      "divides the displayed value, rounding down" in {
        evaluate(118, Divide(7)) shouldEqual 16
      }

      "rounds down again when pressed a second time" in {
        evaluate(16, Divide(7)) shouldEqual 2
      }
    }

    "replace" - {
      "replaces every instance of the digit" in {
        evaluate(101, Replace(1, 8)) shouldEqual 808
      }

      "replaces a displayed 0" in {
        evaluate(0, Replace(0, 8)) shouldEqual 8
      }
    }

    "octal" - {
      "replaces the value with the digits of its octal representation" in {
        evaluate(123, Octal) shouldEqual 173
      }

      "applies again to the result of a previous press" in {
        evaluate(173, Octal) shouldEqual 255
      }
    }

    "backspace" - {
      "removes the rightmost digit" in {
        evaluate(26, Backspace) shouldEqual 2
      }

      "changes a single digit to 0" in {
        evaluate(2, Backspace) shouldEqual 0
      }

      "leaves 0 as 0" in {
        evaluate(0, Backspace) shouldEqual 0
      }
    }
  }
