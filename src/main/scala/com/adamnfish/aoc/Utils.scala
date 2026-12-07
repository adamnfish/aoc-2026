package com.adamnfish.aoc

object Utils:
  object Parsing:
    import fastparse.*, NoWhitespace.*

    def intParser[$: P]: P[Int] =
      P(CharIn("0-9").rep(1).!.map(_.toInt))

  case class Coord(row: Int, col: Int):
    infix def +(other: Coord) = Coord(row + other.row, col + other.col)

    infix def -(other: Coord) = Coord(row - other.row, col - other.col)

    def scaleDown(factor: Int): Coord = Coord(row / factor, col / factor)

    def scaleUp(factor: Int): Coord = Coord(row * factor, col * factor)

    def rotateQuarterTurnClockwise: Coord = Coord(col, -row)

  object Coord:
    given Ordering[Coord] = Ordering.by(c => (c.row, c.col))

    val origin: Coord = Coord(0, 0)

    def halfwayBetween(c1: Coord, c2: Coord): Coord =
      (c1 + c2).scaleDown(2)
