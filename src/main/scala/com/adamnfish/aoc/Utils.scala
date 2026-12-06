package com.adamnfish.aoc

object Utils:
  object Parsing:
    import fastparse.*, NoWhitespace.*

    def intParser[$: P]: P[Int] =
      P(CharIn("0-9").rep(1).!.map(_.toInt))
