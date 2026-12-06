package com.adamnfish.aoc.days

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import com.adamnfish.aoc.days.Day06.*

class Day06Test extends AnyFreeSpec with Matchers:
  "part1" - {
    "solves the example" in {
      val input =
        """7-8
          |6-9,8
          |1-4,6
          |5-7,6,2
          |9-2,4
          |3-1
          |8-3""".stripMargin
      part1(input) shouldEqual "6"
    }
  }

  "Parser" - {
    "parseInputConnections" - {
      "parses a line with a single connection" in {
        Parser.parseInputConnections("7-8").toList shouldEqual List(
          RawConnection(7, Set(8))
        )
      }

      "parses a line with several connections" in {
        Parser.parseInputConnections("5-7,6,2").toList shouldEqual List(
          RawConnection(5, Set(7, 6, 2))
        )
      }

      "parses multi-digit numbers" in {
        Parser.parseInputConnections("12-345,6").toList shouldEqual List(
          RawConnection(12, Set(345, 6))
        )
      }

      "parses one connection per line" in {
        val input =
          """7-8
            |6-9,8
            |1-4,6
            |5-7,6,2
            |9-2,4
            |3-1
            |8-3""".stripMargin
        Parser.parseInputConnections(input).toList shouldEqual List(
          RawConnection(7, Set(8)),
          RawConnection(6, Set(9, 8)),
          RawConnection(1, Set(4, 6)),
          RawConnection(5, Set(7, 6, 2)),
          RawConnection(9, Set(2, 4)),
          RawConnection(3, Set(1)),
          RawConnection(8, Set(3))
        )
      }

      "ignores a trailing newline" in {
        Parser.parseInputConnections("7-8\n6-9\n").toList shouldEqual List(
          RawConnection(7, Set(8)),
          RawConnection(6, Set(9))
        )
      }

      "fails on unparsed characters at the end of a line" in {
        a[RuntimeException] should be thrownBy
          Parser.parseInputConnections("7-8x\n6-9").toList
      }

      "fails on a line without a dash" in {
        a[RuntimeException] should be thrownBy
          Parser.parseInputConnections("7,8").toList
      }

      "fails on a trailing comma" in {
        a[RuntimeException] should be thrownBy
          Parser.parseInputConnections("7-8,").toList
      }
    }
  }
