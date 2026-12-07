package com.adamnfish.aoc.repl

import cats.effect.IO
import cats.effect.std.Env
import fs2.Stream
import fs2.io.file.{Files, Path, PosixPermissions}
import sttp.client4.*
import sttp.client4.httpclient.fs2.HttpClientFs2Backend

/** Downloads a day's puzzle input from adventofcode.com and saves it as that
  * day's `input.txt`.
  *
  * The session cookie is read from the `AOC_SESSION` environment variable, or
  * from `$XDG_CONFIG_HOME/aoc/session` (default `~/.config/aoc/session`).
  */
object Fetch:
  private val userAgent = "aoc-2026 input loader (Scala, sttp)"

  def input(day: Int): IO[Path] =
    for
      _ <- IO.raiseWhen(day < 1)(RuntimeException(s"invalid day: $day"))
      path <- Inputs.file(day, "input")
      exists <- Files[IO].exists(path)
      _ <- IO.raiseWhen(exists)(
        RuntimeException(s"input already saved at $path")
      )
      token <- session
      body <- download(day, token)
      _ <- path.parent.fold(IO.unit)(Files[IO].createDirectories(_))
      _ <- Stream.emit(body).through(Files[IO].writeUtf8(path)).compile.drain
    yield path

  def sessionFile: IO[Path] =
    Inputs.configHome.map(_ / "aoc" / "session")

  /** Whether the `AOC_SESSION` environment variable is set, which takes
    * precedence over the saved session cookie.
    */
  def sessionInEnv: IO[Boolean] =
    Env[IO].get("AOC_SESSION").map(_.exists(_.trim.nonEmpty))

  /** Saves the session cookie, readable only by the user. */
  def saveSession(token: String): IO[Path] =
    val ownerOnly = PosixPermissions.fromOctal("600")
    for
      file <- sessionFile
      _ <- file.parent.fold(IO.unit)(Files[IO].createDirectories(_))
      exists <- Files[IO].exists(file)
      _ <- IO.unlessA(exists)(Files[IO].createFile(file, ownerOnly))
      _ <- ownerOnly.fold(IO.unit)(Files[IO].setPosixPermissions(file, _))
      _ <- Stream.emit(token).through(Files[IO].writeUtf8(file)).compile.drain
    yield file

  private def session: IO[String] =
    Env[IO].get("AOC_SESSION").flatMap {
      case Some(token) if token.trim.nonEmpty => IO.pure(token.trim)
      case _                                  =>
        for
          file <- sessionFile
          exists <- Files[IO].exists(file)
          token <-
            if exists then Files[IO].readUtf8(file).compile.string.map(_.trim)
            else
              IO.raiseError(
                RuntimeException(
                  s"no session found: set AOC_SESSION or save the AoC session cookie to $file"
                )
              )
        yield token
    }

  private def download(day: Int, token: String): IO[String] =
    val request = basicRequest
      .get(uri"https://adventofcode.com/${Inputs.year}/day/$day/input")
      .cookie("session", token)
      .header(
        "User-Agent",
        userAgent,
        onDuplicate = DuplicateHeaderBehavior.Replace
      )
    HttpClientFs2Backend
      .resource[IO]()
      .use(request.send(_))
      .flatMap { response =>
        IO.fromEither(
          response.body.left.map(body =>
            RuntimeException(
              s"adventofcode.com returned ${response.code}: ${body.trim}"
            )
          )
        )
      }
