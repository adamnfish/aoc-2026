package com.adamnfish.aoc.repl

import com.adamnfish.aoc.repl.{Command, Part}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

class CommandTest extends AnyFreeSpec with Matchers:
  "parse" - {
    "parses a solve command" in {
      Command.parse("1 2 example") shouldBe Right(
        Command.Solve(1, Part.Two, "example")
      )
    }

    "tolerates extra whitespace" in {
      Command.parse("  12   1  input ") shouldBe Right(
        Command.Solve(12, Part.One, "input")
      )
    }

    "parses a load command" in {
      Command.parse("load 3") shouldBe Right(Command.Load(3))
    }

    "parses a replay command" in {
      Command.parse("r") shouldBe Right(Command.Replay)
    }

    "parses a performance check of the previous command" in {
      Command.parse("p") shouldBe Right(Command.Perf(None))
    }

    "parses a performance check of a given solve" in {
      Command.parse("p 1 2 input") shouldBe Right(
        Command.Perf(Some(Command.Solve(1, Part.Two, "input")))
      )
    }

    "rejects a performance check with an invalid part" in {
      Command.parse("p 1 3 input").isLeft shouldBe true
    }

    "parses a help command" in {
      Command.parse("help") shouldBe Right(Command.Help)
    }

    "accepts the short and long name of each command" in {
      for name <- List("r", "repeat") do
        Command.parse(name) shouldBe Right(Command.Replay)
      for name <- List("h", "help") do
        Command.parse(name) shouldBe Right(Command.Help)
      for name <- List("l", "load") do
        Command.parse(s"$name 3") shouldBe Right(Command.Load(3))
      for name <- List("p", "perf") do
        Command.parse(name) shouldBe Right(Command.Perf(None))
        Command.parse(s"$name 1 2 input") shouldBe Right(
          Command.Perf(Some(Command.Solve(1, Part.Two, "input")))
        )
    }

    "parses a session command" in {
      for name <- List("s", "session") do
        Command.parse(s"$name abc123") shouldBe Right(
          Command.SaveSession("abc123")
        )
    }

    "strips a `session=` prefix from a pasted cookie" in {
      Command.parse("s session=abc123") shouldBe Right(
        Command.SaveSession("abc123")
      )
    }

    "rejects a non-numeric day" in {
      Command.parse("one 1 example").isLeft shouldBe true
    }

    "rejects a load command with a non-numeric day" in {
      Command.parse("load three").isLeft shouldBe true
    }

    "rejects a part other than 1 or 2" in {
      Command.parse("1 3 example").isLeft shouldBe true
    }

    "rejects the wrong number of arguments" in {
      Command.parse("1 1").isLeft shouldBe true
    }
  }
