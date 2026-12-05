package com.adamnfish.aoc.days

import com.adamnfish.aoc.Day
import fastparse.Parsed

import scala.annotation.tailrec

object Day05 extends Day:
  def part1(input: String): String =
    Parser.parseLine(input.trim) match
      case failure: Parsed.Failure =>
        throw new RuntimeException(
          s"Failed to parse input: ${failure.trace().longMsg}"
        )
      case Parsed.Success(operations, _) =>
        val permutations = allPermutationsFor3(operations)
        obtainableNumbers(0, permutations).sum.toString

  def part2(input: String): String =
    ???

  def allPermutationsFor3(
      operations: Seq[Operation]
  ): Iterator[Seq[Operation]] =
    for {
      a <- operations.iterator
      b <- operations.iterator
      c <- operations.iterator
    } yield Seq(a, b, c)

  def obtainableNumbers(
      start: Int,
      allOperations: Iterator[Seq[Operation]]
  ): Set[Long] = {
    @tailrec
    def loop(
        acc: Set[Long],
        remainingOperations: Iterator[Seq[Operation]]
    ): Set[Long] = {
      if (remainingOperations.isEmpty) acc
      else
        val instructions = remainingOperations.next()
        val (_, newAcc) = instructions.foldLeft(start.toLong, acc) {
          case ((runningTotal, runningAcc), op) =>
            val next = evaluate(runningTotal, op)
            (next, runningAcc + next)
        }
        loop(newAcc, remainingOperations)
    }
    loop(Set.empty[Long], allOperations)
  }

  def evaluate(n: Long, operation: Operation): Long =
    operation match {
      case Operation.Append(app)       => (n.toString + app.toString).toLong
      case Operation.Multiply(by)      => n * by
      case Operation.Divide(by)        => n / by
      case Operation.Octal             => n.toOctalString.toLong
      case Operation.Replace(from, to) =>
        n.toString.replace(from.toString, to.toString).toLong
      case Operation.Backspace =>
        if (n < 10) 0
        else n.toString.init.toLong
    }

  enum Operation:
    case Append(n: Int)
    case Multiply(by: Int)
    case Divide(by: Int)
    case Replace(from: Int, to: Int)
    case Octal
    case Backspace

  object Parser:
    import fastparse.*, NoWhitespace.*

    def parseLine(line: String): Parsed[Seq[Operation]] =
      parse(line, parser(using _))

    def parser[$: P]: P[Seq[Operation]] =
      P(
        Start ~ operationParser.rep(sep = " ") ~ End
      )
    def operationParser[$: P]: P[Operation] =
      P(
        "[" ~/ (octal | backspace | replace | multiply | divide | append) ~/ "]"
      )
    def append[$: P]: P[Operation.Append] =
      P(intParser.!).map(n => Operation.Append(n.toInt))
    def multiply[$: P]: P[Operation.Multiply] =
      P("*" ~/ intParser.!).map(n => Operation.Multiply(n.toInt))
    def divide[$: P]: P[Operation.Divide] =
      P("/" ~/ intParser.!).map(n => Operation.Divide(n.toInt))
    def replace[$: P]: P[Operation.Replace] =
      P(intParser.! ~ "->" ~/ intParser.!).map { case (from, to) =>
        Operation.Replace(from.toInt, to.toInt)
      }
    def octal[$: P]: P[Operation] =
      P("oct").map(_ => Operation.Octal)
    def backspace[$: P]: P[Operation] =
      P("bksp").map(_ => Operation.Backspace)

    def intParser[$: P]: P[Int] = P(CharsWhileIn("0-9").!.map(_.toInt))
