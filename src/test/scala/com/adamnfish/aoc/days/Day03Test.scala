package com.adamnfish.aoc.days

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import com.adamnfish.aoc.days.Day03.*

class Day03Test extends AnyFreeSpec with Matchers:
  "part1" - {
    "solves the examples" - {
      "example 1" in {
        val input =
          """#...#
            |.....
            |.....
            |.....
            |#...#""".stripMargin
        part1(input) shouldEqual "1"
      }

      "example 2" in {
        val input =
          """.#..#
            |.....
            |.....
            |.#..#
            |.....""".stripMargin
        part1(input) shouldEqual "1"
      }

      "example 3" in {
        val input =
          """.....
            |.....
            |.##..
            |.##..
            |.....""".stripMargin
        part1(input) shouldEqual "1"
      }

      "example 4" in {
        val input =
          """#.###
            |.##.#
            |##.##
            |.#.#.
            |.##.#""".stripMargin
        part1(input) shouldEqual "1"
      }

      "example 5" in {
        val input =
          """#..#
            |.##.
            |.##.
            |#..#""".stripMargin
        part1(input) shouldEqual "2"
      }

      "example 6" in {
        val input =
          """#...#
            |.....
            |..#.#
            |.....
            |#.#.#""".stripMargin
        part1(input) shouldEqual "2"
      }

      "example 7" in {
        val input =
          """#...#..
            |.......
            |..#...#
            |.......
            |#...#..
            |.......
            |..#...#""".stripMargin
        part1(input) shouldEqual "2"
      }

      "example 8" in {
        val input =
          """.##..
            |.##.#
            |.....
            |#.##.
            |..##.""".stripMargin
        part1(input) shouldEqual "2"
      }

      "example 9" in {
        val input =
          """#.#.#
            |.....
            |#.#.#
            |.....
            |#.#.#""".stripMargin
        part1(input) shouldEqual "5"
      }

      "example 10" in {
        val input =
          """#####
            |#####
            |#####
            |#####
            |#####""".stripMargin
        part1(input) shouldEqual "30"
      }
    }
  }

  "part2" - {
    "solves the examples" - {
      "example 1" in {
        val input =
          """#...#
            |.....
            |.....
            |.....
            |#...#""".stripMargin
        part2(input) shouldEqual "1"
      }

      "example 2" in {
        val input =
          """.#...
            |....#
            |.....
            |#....
            |...#.""".stripMargin
        part2(input) shouldEqual "1"
      }

      "example 3" in {
        val input =
          """..#..
            |.....
            |#...#
            |.....
            |..#..""".stripMargin
        part2(input) shouldEqual "1"
      }

      "example 4" in {
        val input =
          """....#..
            |.......
            |#......
            |.......
            |......#
            |.......
            |..#....""".stripMargin
        part2(input) shouldEqual "1"
      }

      "example 5" in {
        val input =
          """#..#..#
            |.......
            |.......
            |#..#..#
            |.......
            |.......
            |#..#..#""".stripMargin
        part2(input) shouldEqual "6"
      }

      "example 6" in {
        val input =
          """..#....
            |....#..
            |.#....#
            |...#...
            |#....#.
            |..#....
            |....#..""".stripMargin
        part2(input) shouldEqual "6"
      }

      "example 7" in {
        val input =
          """#.###
            |.##.#
            |##.##
            |.#.#.
            |.##.#""".stripMargin
        part2(input) shouldEqual "5"
      }

      "example 8" in {
        val input =
          """#######
            |#######
            |#######
            |#######
            |#######
            |#######
            |#######""".stripMargin
        part2(input) shouldEqual "196"
      }
    }
  }

  "buildTreeData" - {
    "parses this example" in {
      val input =
        """#..
          |.#.
          |..#""".stripMargin
      buildTreeData(input) shouldEqual Map(
        0 -> Set(0),
        1 -> Set(1),
        2 -> Set(2)
      )
    }

    "parses another example" in {
      val input =
        """#.#
          |.#.
          |#.#""".stripMargin
      buildTreeData(input) shouldEqual Map(
        0 -> Set(0, 2),
        1 -> Set(1),
        2 -> Set(0, 2)
      )
    }
  }
