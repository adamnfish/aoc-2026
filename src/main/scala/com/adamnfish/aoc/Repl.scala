package com.adamnfish.aoc

import cats.effect.IO
import cats.effect.std.Console
import fs2.io.file.Files
import fs2.{Stream, text}

import scala.concurrent.duration.FiniteDuration

object Repl:
  private val quitCommands = Set("quit", "exit", ":q")

  def run(days: Map[Int, Day]): IO[Unit] =
    val commands =
      fs2.io
        .stdinUtf8[IO](4096)
        .through(text.lines)
        .map(_.trim)
        .takeWhile(line => !quitCommands.contains(line))
        .evalMap(line => handle(days, line) *> prompt)
    (Stream.exec(intro *> prompt) ++ commands).compile.drain *>
      Console[IO].println("")

  private def intro: IO[Unit] =
    Console[IO].println(Output.intro.render)

  private def prompt: IO[Unit] =
    Console[IO].print(Output.prompt.render)

  private def handle(days: Map[Int, Day], line: String): IO[Unit] =
    if line.isEmpty then IO.unit
    else
      Command.parse(line) match
        case Left(error)    => Console[IO].println(Output.warning(error).render)
        case Right(command) => execute(days, command)

  private def execute(days: Map[Int, Day], command: Command): IO[Unit] =
    days.get(command.day) match
      case None =>
        Console[IO].println(
          Output
            .warning(s"No solution registered for day ${command.day}")
            .render
        )
      case Some(day) =>
        for
          path <- Inputs.file(command.day, command.file)
          exists <- Files[IO].exists(path)
          _ <-
            if !exists then
              Console[IO].println(
                Output.warning(s"Input file not found: $path").render
              )
            else
              Console[IO].println(Output.header(command).render) *>
                day.solve(command.part, path).attempt.timed.flatMap {
                  (duration, result) => report(duration, result)
                }
        yield ()

  private def report(
      duration: FiniteDuration,
      result: Either[Throwable, String]
  ): IO[Unit] =
    val outcome = result.fold(Output.failure, Output.answer)
    Console[IO].println(outcome.render) *>
      Console[IO].println(Output.runTime(duration).render)
