package com.adamnfish.aoc

import cats.effect.IO
import cats.effect.std.Console
import fansi.Str
import fs2.io.file.Files
import fs2.{Stream, text}

import scala.concurrent.duration.FiniteDuration

object Repl:
  /** Under `sbt ~run`, ending the REPL with Ctrl-D lets sbt recompile any
    * changed sources and start a fresh REPL.
    *
    * TODO: watch `src/main` with `Files[IO].watch` and exit when a source file
    * changes, so that `~run` restarts the REPL automatically on save?
    */
  def run(days: Map[Int, Day], initial: Option[String]): IO[Unit] =
    val initialLines =
      Stream.emits(initial.toList).evalTap(line => Console[IO].println(line))
    val stdinLines = fs2.io.stdinUtf8[IO](4096).through(text.lines)
    val commands =
      (initialLines ++ stdinLines)
        .map(_.trim)
        .takeWhile(line => !quitCommands.contains(line))
        .evalMapAccumulate(Option.empty[Command]) { (last, line) =>
          handle(days, last, line).flatTap(_ => prompt).map((_, ()))
        }
    (Stream.exec(show(Output.intro) *> prompt) ++ commands).compile.drain *>
      Console[IO].println("")

  private val quitCommands = Set("quit", "exit", ":q")

  private def prompt: IO[Unit] =
    Console[IO].print(Output.prompt.render)

  private def show(str: Str): IO[Unit] =
    Console[IO].println(str.render)

  /** Runs the command on the given id, returning the command that `r` will
    * repeat next.
    */
  private def handle(
      days: Map[Int, Day],
      last: Option[Command],
      line: String
  ): IO[Option[Command]] =
    if line.isEmpty then IO.pure(last)
    else
      Command.parse(line) match
        case Left(error) =>
          show(Output.warning(error)).as(last)
        case Right(Command.Replay) =>
          last match
            case None =>
              show(Output.warning("No previous command to repeat")).as(last)
            case Some(command) =>
              execute(days, command).as(last)
        case Right(command) =>
          execute(days, command).as(Some(command))

  private def execute(days: Map[Int, Day], command: Command): IO[Unit] =
    (command match
      case solve: Command.Solve => runSolution(days, solve)
      case load: Command.Load   => loadInput(load)
      case Command.Replay       => IO.unit
    ).handleErrorWith(error => show(Output.failure(error)))

  private def runSolution(
      days: Map[Int, Day],
      command: Command.Solve
  ): IO[Unit] =
    days.get(command.day) match
      case None =>
        show(Output.warning(s"No solution registered for day ${command.day}"))
      case Some(day) =>
        Inputs.file(command.day, command.file).flatMap { path =>
          Files[IO]
            .exists(path)
            .ifM(
              Files[IO].readUtf8(path).compile.string.flatMap { input =>
                show(Output.solveHeader(command)) *>
                  solve(day, command.part, input).attempt.timed.flatMap {
                    (duration, result) =>
                      report(
                        duration,
                        result.fold(Output.failure, Output.answer)
                      )
                  }
              },
              show(
                Output.warning(s"Input file `${command.file}` not found: $path")
              )
            )
        }

  /** Cats Effect treats a `StackOverflowError` as fatal and would shut down the
    * REPL, so it is rethrown as an ordinary failure. The stack has unwound by
    * the time it is caught.
    */
  private def solve(day: Day, part: Part, input: String): IO[String] =
    IO {
      try day.solve(part, input)
      catch
        case error: StackOverflowError =>
          throw RuntimeException("Stack overflow", error)
    }

  private def loadInput(command: Command.Load): IO[Unit] =
    show(Output.loadHeader(command)) *>
      Fetch.input(command.day).attempt.timed.flatMap { (duration, result) =>
        report(
          duration,
          result.fold(error => Output.error(error.getMessage), Output.saved)
        )
      }

  private def report(duration: FiniteDuration, outcome: Str): IO[Unit] =
    show(outcome) *> show(Output.runTime(duration))
