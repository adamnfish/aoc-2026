package com.adamnfish.aoc.repl

import cats.effect.IO
import cats.effect.std.Console
import com.adamnfish.aoc.*
import fansi.Str
import fs2.io.file.Files
import fs2.{Stream, text}

import scala.concurrent.duration.*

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
        .takeWhile(line => !Command.quitLines.contains(line))
        .evalMapAccumulate(Option.empty[Command]) { (last, line) =>
          handle(days, last, line).flatTap(_ => prompt).map((_, ()))
        }
    (Stream.exec(show(Output.intro) *> prompt) ++ commands).compile.drain *>
      Console[IO].println("")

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
        case Right(save: Command.SaveSession) =>
          execute(days, save).as(last)
        case Right(Command.Help) =>
          show(Output.usage).as(last)
        case Right(Command.Replay) =>
          last match
            case None =>
              show(Output.warning("No previous command to repeat")).as(last)
            case Some(command) =>
              execute(days, command).as(last)
        case Right(Command.Perf(None)) =>
          last match
            case Some(solve: Command.Solve) =>
              execute(days, Command.Perf(Some(solve))).as(last)
            case _ =>
              show(Output.warning("No previous solution to check")).as(last)
        case Right(perf @ Command.Perf(Some(solve))) =>
          execute(days, perf).as(Some(solve))
        case Right(command) =>
          execute(days, command).as(Some(command))

  private def execute(days: Map[Int, Day], command: Command): IO[Unit] =
    (command match
      case solve: Command.Solve       => runSolution(days, solve)
      case load: Command.Load         => loadInput(load)
      case Command.Perf(Some(solve))  => checkPerformance(days, solve)
      case Command.SaveSession(token) => saveSession(token)
      case Command.Perf(None) | Command.Replay | Command.Help => IO.unit
    ).handleErrorWith(error => show(Output.failure(error)))

  private def runSolution(
      days: Map[Int, Day],
      command: Command.Solve
  ): IO[Unit] =
    withInput(days, command) { (day, input) =>
      show(Output.solveHeader(command)) *>
        solve(day, command.part, input).attempt.timed.flatMap {
          (duration, result) =>
            report(duration, result.fold(Output.failure, Output.answer))
        }
    }

  /** Runs the solution repeatedly (see [[PerfCheck]]) and summarises the run
    * times. A failing run ends the check.
    */
  private def checkPerformance(
      days: Map[Int, Day],
      command: Command.Solve
  ): IO[Unit] =
    withInput(days, command) { (day, input) =>
      // `shown` is when the progress line was last updated
      def loop(
          started: FiniteDuration,
          shown: Option[FiniteDuration],
          times: Vector[FiniteDuration],
          answers: Set[String]
      ): IO[Either[Throwable, PerfRuns]] =
        IO.monotonic.flatMap { now =>
          val elapsed = now - started
          val showProgress = shown.forall(now - _ >= progressInterval)
          if !PerfCheck.keepGoing(times.size, elapsed) then
            IO.pure(Right(PerfRuns(times, answers)))
          else
            IO.whenA(showProgress)(
              Console[IO].print(Output.perfProgress(times.size, elapsed))
            ) *>
              solve(day, command.part, input).attempt.timed.flatMap {
                case (duration, Right(answer)) =>
                  val nextShown = if showProgress then Some(now) else shown
                  loop(started, nextShown, times :+ duration, answers + answer)
                case (_, Left(error)) =>
                  IO.pure(Left(error))
              }
        }

      show(Output.perfHeader(command)) *>
        IO.monotonic
          .flatMap(loop(_, None, Vector.empty, Set.empty))
          .flatTap(_ => Console[IO].print(Output.clearLine))
          .flatMap {
            case Left(error) =>
              show(Output.failure(error))
            case Right(runs) =>
              val answerOutput =
                if runs.answers.size == 1 then Output.answer(runs.answers.head)
                else Output.inconsistentAnswers(runs.answers)
              show(answerOutput) *>
                show(Output.perfSummary(PerfCheck.summarise(runs.times)))
          }
    }

  private val progressInterval = 100.millis

  private case class PerfRuns(
      times: Vector[FiniteDuration],
      answers: Set[String]
  )

  /** Looks up the day's solution and reads the chosen input file. */
  private def withInput(days: Map[Int, Day], command: Command.Solve)(
      f: (Day, String) => IO[Unit]
  ): IO[Unit] =
    days.get(command.day) match
      case None =>
        show(Output.warning(s"No solution registered for day ${command.day}"))
      case Some(day) =>
        Inputs.file(command.day, command.file).flatMap { path =>
          Files[IO]
            .exists(path)
            .ifM(
              Files[IO].readUtf8(path).compile.string.flatMap(f(day, _)),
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

  private def saveSession(token: String): IO[Unit] =
    show(Output.sessionHeader) *>
      Fetch.saveSession(token).attempt.flatMap {
        case Left(error) => show(Output.error(error.getMessage))
        case Right(path) =>
          show(Output.saved(path)) *>
            Fetch.sessionInEnv.ifM(
              show(
                Output.warning(
                  "AOC_SESSION is set, and `load` uses it instead of the saved cookie"
                )
              ),
              IO.unit
            )
      }

  private def report(duration: FiniteDuration, outcome: Str): IO[Unit] =
    show(outcome) *> show(Output.runTime(duration))
