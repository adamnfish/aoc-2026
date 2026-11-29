package com.adamnfish.aoc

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
    Bold.On(s"Advent of Code ${Inputs.year}") ++
      Bold.Faint(s"  ${Command.usage}, or `quit` to exit")

  def solveHeader(command: Command.Solve): Str =
    dayField(command.day) ++ divider ++
      field("part", command.part.number.toString) ++ divider ++
      field("file", command.file)

  def loadHeader(command: Command.Load): Str =
    Bold.On("load") ++ divider ++ dayField(command.day)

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
    val colour =
      if duration < warnAfter then Color.Green
      else if duration < slowAfter then Color.Yellow
      else Color.Red
    Bold.Faint("⏱ ") ++ (Bold.Faint ++ colour)(formatDuration(duration))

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
