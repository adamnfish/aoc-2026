package com.adamnfish.aoc

import cats.effect.{IO, IOApp}

object Main extends IOApp.Simple:
  def run: IO[Unit] =
    Repl.run(Days.all)
