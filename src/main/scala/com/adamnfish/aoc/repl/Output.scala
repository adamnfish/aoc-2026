package com.adamnfish.aoc.repl

import com.adamnfish.aoc.repl.{Command, Inputs}
import fansi.{Bold, Color, Str}
import fs2.io.file.Path

import java.io.{PrintWriter, StringWriter}
import scala.concurrent.duration.*

/** Styling for the REPL's terminal output. */
object Output:
  /** Run times at or above these are shown as slow. */
  val warnAfter: FiniteDuration = 1.second
  val slowAfter: FiniteDuration = 10.seconds

  private val divider = Bold.Faint(" │ ")

  val prompt: Str = Color.Cyan("> ")

  def intro: Str =
    Bold.On(s"Advent of Code ${Inputs.year}") ++ Str("\n") ++ usage

  /** The commands, one per line, with their descriptions lined up. */
  def usage: Str =
    val width = Command.usage.map(_._1.length).max
    Command.usage
      .map { (syntax, description) =>
        Str("  ") ++ Color.Cyan(syntax.padTo(width, ' ')) ++
          Bold.Faint(s"  $description")
      }
      .reduce(_ ++ Str("\n") ++ _)

  def solveHeader(command: Command.Solve): Str =
    dayField(command.day) ++ divider ++
      field("part", command.part.number.toString) ++ divider ++
      field("file", command.file)

  def perfHeader(command: Command.Solve): Str =
    solveHeader(command) ++ divider ++ Bold.On("performance check")

  /** Shown while the runs are in progress, on a line that is overwritten. */
  def perfProgress(runs: Int, elapsed: FiniteDuration): String =
    val line = Bold.Faint(
      s"running… $runs runs, ${formatDuration(elapsed)} " +
        s"(up to ${PerfCheck.budget.toSeconds} s)"
    )
    clearLine + line.render

  val clearLine: String = "\r\u001b[2K"

  def inconsistentAnswers(answers: Set[String]): Str =
    warning(
      s"Runs gave ${answers.size} different answers: " +
        answers.toList.sorted.take(3).mkString(", ")
    )

  /** A sparkline of every run followed by a summary of each phase. Warm-up runs
    * are faint and measured runs are green, in the sparkline and the summary
    * alike, so the summary's timings are not coloured by speed.
    */
  def perfSummary(summary: PerfCheck.Summary): Str =
    import summary.settled
    // Warm-up and measured runs get half the sparkline each, so that no column
    // mixes the two
    val (warmupTimes, measuredTimes) = summary.times.splitAt(summary.warmup)
    val warmupColumns = PerfCheck.warmupColumns(warmupTimes, sparkWidth / 2)
    val columns =
      warmupColumns ++ PerfCheck.sparkColumns(measuredTimes, sparkWidth / 2)
    val (warmup, measured) = PerfCheck
      .sparkLevels(columns, sparkChars.length)
      .map(sparkChars)
      .splitAt(warmupColumns.size)
    val lines = List(
      perfLine(
        Bold.Faint,
        "runs",
        warmupStyle(warmup.mkString) ++
          measuredStyle(measured.mkString)
      ),
      perfLine(
        Bold.Faint,
        "",
        Bold.Faint(
          s"log scale, ${formatDuration(columns.min)} … " +
            s"${formatDuration(columns.max)}"
        )
      ),
      perfLine(
        warmupStyle,
        "warm-up",
        warmupStyle(
          s"${summary.warmup} runs, first run took ${formatDuration(summary.first)}"
        )
      ),
      perfLine(measuredStyle, "measured", Str(s"${summary.measured} runs")),
      perfLine(
        measuredStyle,
        "  median",
        Bold.On(formatDuration(settled.median)) ++
          Bold.Faint(f"  ${summary.speedup}%.1f× the speed of the first run")
      ),
      perfLine(
        measuredStyle,
        "  mean ± σ",
        Str(
          s"${formatDuration(settled.mean)} ± ${formatDuration(settled.stdDev)}"
        )
      ),
      perfLine(
        measuredStyle,
        "  min … max",
        Str(s"${formatDuration(settled.min)} … ${formatDuration(settled.max)}")
      )
    ) ++ Option
      .unless(summary.settledDown)(
        warning(
          f"Run time changed by ${summary.drift * 100}%+.0f%% across the " +
            "measured runs, so it may not have settled"
        )
      )
      .toList
    lines.reduce(_ ++ Str("\n") ++ _)

  private val warmupStyle = Bold.Faint
  private val measuredStyle = Color.Green
  private val sparkWidth = 60
  private val sparkChars = "▁▂▃▄▅▆▇█".toVector

  private def perfLine(style: fansi.Attrs, label: String, value: Str): Str =
    style(f"$label%-12s") ++ value

  def loadHeader(command: Command.Load): Str =
    Bold.On("load") ++ divider ++ dayField(command.day)

  val sessionHeader: Str = Bold.On("session")

  def saved(path: Path): Str =
    Bold.Faint("saved to ") ++ Bold.On(path.toString)

  def answer(answer: String): Str =
    Bold.On(answer)

  def failure(error: Throwable): Str =
    val trace = StringWriter()
    error.printStackTrace(PrintWriter(trace))
    Color.Red(Bold.On("FAILED")) ++ Str("\n") ++
      Color.Red(trace.toString.stripLineEnd)

  def error(message: String): Str =
    Color.Red(Bold.On("FAILED")) ++ Str(" ") ++ Color.Red(message)

  def runTime(duration: FiniteDuration): Str =
    Bold.Faint("⏱ ") ++ timing(duration)

  private def timing(duration: FiniteDuration): Str =
    val colour =
      if duration < warnAfter then Color.Green
      else if duration < slowAfter then Color.Yellow
      else Color.Red
    (Bold.Faint ++ colour)(formatDuration(duration))

  def warning(message: String): Str =
    Color.Yellow(message)

  private def dayField(day: Int): Str =
    field("day", f"$day%2d")

  private def field(label: String, value: String): Str =
    Bold.Faint(s"$label ") ++ Bold.On(value)

  private def formatDuration(duration: FiniteDuration): String =
    val millis = duration.toNanos / 1e6
    if millis < 1000 then f"$millis%.3f ms"
    else f"${millis / 1000}%.3f s"
