package com.adamnfish.aoc

import cats.effect.{ExitCode, IO, IOApp}

/** Any arguments are treated as the REPL's first line of input, so that
  * `sbt "~run 1 1 example"` runs that solution each time the REPL starts.
  */
object Main extends IOApp:
  def run(args: List[String]): IO[ExitCode] =
    val initial = Option.when(args.nonEmpty)(args.mkString(" "))
    Repl.run(Days.all, initial).as(ExitCode.Success)
