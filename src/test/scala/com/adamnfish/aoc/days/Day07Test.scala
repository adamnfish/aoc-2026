package com.adamnfish.aoc.days

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import com.adamnfish.aoc.Utils.Coord
import com.adamnfish.aoc.days.Day07.*

class Day07Test extends AnyFreeSpec with Matchers:
  val exampleInput =
    """A is at 10606,13707
      |B is +17,-161 from A
      |C is -91,+60 from D
      |E is at 10379,13888
      |G is +0,-0 from H
      |SHOVEL is between F and C
      |F is at 9960,13817
      |D is between E and B""".stripMargin

  "part1" - {
    "solves the example" in {
      part1(exampleInput) shouldEqual "10185,13797"
    }
  }

  "Parser" - {
    "parseInputLine" - {
      "parses a fixed location" in {
        Parser.parseInputLine("A is at 10606,13707") shouldEqual
          (ID("A") -> Instruction.At(Coord(10606, 13707)))
      }

      "parses a signed offset from another location" in {
        Parser.parseInputLine("B is +17,-161 from A") shouldEqual
          (ID("B") -> Instruction.From(Coord(17, -161), ID("A")))
      }

      "parses a signed zero offset" in {
        Parser.parseInputLine("G is +0,-0 from H") shouldEqual
          (ID("G") -> Instruction.From(Coord(0, 0), ID("H")))
      }

      "parses a location between two others" in {
        Parser.parseInputLine("SHOVEL is between F and C") shouldEqual
          (ID("SHOVEL") -> Instruction.Between(ID("F"), ID("C")))
      }

      "fails on an unrecognised instruction" in {
        a[RuntimeException] should be thrownBy
          Parser.parseInputLine("A is near B")
      }

      "fails on unparsed characters at the end of a line" in {
        a[RuntimeException] should be thrownBy
          Parser.parseInputLine("A is at 1,2x")
      }
    }

    "parseInput" - {
      "parses every line of the example" in {
        Parser.parseInput(exampleInput) shouldEqual Map(
          ID("A") -> Seq(Instruction.At(Coord(10606, 13707))),
          ID("B") -> Seq(Instruction.From(Coord(17, -161), ID("A"))),
          ID("C") -> Seq(Instruction.From(Coord(-91, 60), ID("D"))),
          ID("E") -> Seq(Instruction.At(Coord(10379, 13888))),
          ID("G") -> Seq(Instruction.From(Coord(0, 0), ID("H"))),
          ID("SHOVEL") -> Seq(Instruction.Between(ID("F"), ID("C"))),
          ID("F") -> Seq(Instruction.At(Coord(9960, 13817))),
          ID("D") -> Seq(Instruction.Between(ID("E"), ID("B")))
        )
      }

      "ignores blank lines and surrounding whitespace" in {
        Parser.parseInput("\n  A is at 1,2  \n\nB is +1,+1 from A\n") shouldEqual Map(
          ID("A") -> Seq(Instruction.At(Coord(1, 2))),
          ID("B") -> Seq(Instruction.From(Coord(1, 1), ID("A")))
        )
      }

      "keeps every instruction for an ID that is defined more than once, in input order" in {
        val input =
          """KHQGDQ is between DCGGF and QW
            |GCPCT is +181,+71 from CMQBFB
            |KHQGDQ is between MRM and NNTJGB
            |GCPCT is +181,+71 from CD
            |KHQGDQ is at 5,6
            |A is at 1,2""".stripMargin
        Parser.parseInput(input) shouldEqual Map(
          ID("KHQGDQ") -> Seq(
            Instruction.Between(ID("DCGGF"), ID("QW")),
            Instruction.Between(ID("MRM"), ID("NNTJGB")),
            Instruction.At(Coord(5, 6))
          ),
          ID("GCPCT") -> Seq(
            Instruction.From(Coord(181, 71), ID("CMQBFB")),
            Instruction.From(Coord(181, 71), ID("CD"))
          ),
          ID("A") -> Seq(Instruction.At(Coord(1, 2)))
        )
      }
    }
  }
