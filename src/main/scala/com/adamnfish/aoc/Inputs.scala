package com.adamnfish.aoc

import cats.effect.IO
import cats.effect.std.Env
import fs2.io.file.{Files, Path}

/** Puzzle inputs live outside the repository, following the XDG base directory
  * convention:
  *
  * `$XDG_DATA_HOME/aoc/2026/day01/example.txt`
  *
  * where `XDG_DATA_HOME` defaults to `~/.local/share`.
  */
object Inputs:
  val year = 2026

  def dataHome: IO[Path] =
    Env[IO].get("XDG_DATA_HOME").flatMap {
      case Some(dir) if dir.nonEmpty => IO.pure(Path(dir))
      case _ => Files[IO].userHome.map(_ / ".local" / "share")
    }

  def dayDir(day: Int): IO[Path] =
    dataHome.map(_ / "aoc" / year.toString / f"day$day%02d")

  def file(day: Int, name: String): IO[Path] =
    dayDir(day).map(_ / s"$name.txt")
