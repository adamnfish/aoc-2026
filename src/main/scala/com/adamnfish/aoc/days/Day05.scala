package com.adamnfish.aoc.days

import com.adamnfish.aoc.Day

import scala.annotation.tailrec

object Day05 extends Day:
  def part1(input: String): String =
    val operations = Parser.parseLine(input)
    val combinations = allCombinationsOf3(operations)
    obtainableNumbers(0L, combinations).sum.toString

  def allCombinationsOf3(
      operations: Seq[Operation]
  ): Iterator[Seq[Operation]] =
    for {
      a <- operations.iterator
      b <- operations.iterator
      c <- operations.iterator
    } yield Seq(a, b, c)

  def obtainableNumbers(
      start: Long,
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
        val (_, newAcc) = instructions.foldLeft(start, acc) {
          case ((runningTotal, runningAcc), op) =>
            val next = evaluate1(runningTotal, op)
            (next, runningAcc + next)
        }
        loop(newAcc, remainingOperations)
    }
    loop(Set.empty[Long], allOperations)
  }

  def evaluate1(n: Long, operation: Operation): Long =
    operation match
      case Operation.Append(app)       => (n.toString + app.toString).toLong
      case Operation.Multiply(by)      => n * by
      case Operation.Divide(by)        => n / by
      case Operation.Octal             => n.toOctalString.toLong
      case Operation.Replace(from, to) =>
        n.toString.replace(from.toString, to.toString).toLong
      case Operation.Backspace =>
        n / 10

  // Note: We can stick to Ints for part2, since we're limited to 4 digits
  def part2(input: String): String =
    val operations = Parser.parseLine(input)
    @tailrec
    def loop(
        allReachableNumbers: Set[Int],
        mostRecentLayer: Set[Int]
    ): Set[Int] =
      val discovered: Set[Int] = mostRecentLayer.foldLeft(Set.empty[Int]) {
        case (discoveries, n) =>
          operations.foldLeft(discoveries) { case (innerAcc, op) =>
            innerAcc + evaluate2(n, op)
          }
      }
      val newlyDiscovered = discovered -- allReachableNumbers
      if (newlyDiscovered.isEmpty)
        allReachableNumbers
      else
        val newAllReachableNumbers = allReachableNumbers ++ newlyDiscovered
        loop(newAllReachableNumbers, newlyDiscovered)
    loop(Set(0), Set(0)).sum.toString

  /** In this version we ignore steps that go over 4 digits. This check only
    * matters for operations that could have an answer with more digits than the
    * input
    */
  def evaluate2(n: Int, operation: Operation): Int =
    operation match
      case Operation.Append(app) =>
        val result = (n.toString + app.toString).toInt
        if (result > 9999) n
        else result
      case Operation.Multiply(by) =>
        val result = n * by
        if (result > 9999) n
        else result
      case Operation.Divide(by) => // cannot increase # digits
        n / by
      case Operation.Octal =>
        val result = n.toOctalString.toInt
        if (result > 9999) n
        else result
      case Operation.Replace(from, to) => // cannot increase # digits
        n.toString.replace(from.toString, to.toString).toInt
      case Operation.Backspace => // cannot increase # digits
        n / 10

  // shared

  enum Operation:
    case Append(n: Int)
    case Multiply(by: Int)
    case Divide(by: Int)
    case Replace(from: Int, to: Int)
    case Octal
    case Backspace

  object Parser:
    import fastparse.*, NoWhitespace.*

    def parseLine(line: String): Seq[Operation] =
      parse(line.trim, parser(using _)) match
        case failure: Parsed.Failure =>
          throw new RuntimeException(
            s"Failed to parse input: ${failure.trace().longMsg}"
          )
        case Parsed.Success(operations, _) =>
          operations

    def parser[$: P]: P[Seq[Operation]] =
      P(
        Start ~ operationParser.rep(sep = " ") ~ End
      )
    def operationParser[$: P]: P[Operation] =
      P(
        "[" ~/ (octal | backspace | replace | multiply | divide | append) ~/ "]"
      )
    def append[$: P]: P[Operation.Append] =
      P(intParser).map(Operation.Append(_))
    def multiply[$: P]: P[Operation.Multiply] =
      P("*" ~/ intParser).map(Operation.Multiply(_))
    def divide[$: P]: P[Operation.Divide] =
      P("/" ~/ intParser).map(Operation.Divide(_))
    def replace[$: P]: P[Operation.Replace] =
      P(intParser ~ "->" ~/ intParser).map(Operation.Replace(_, _))
    def octal[$: P]: P[Operation] =
      P("oct").map(_ => Operation.Octal)
    def backspace[$: P]: P[Operation] =
      P("bksp").map(_ => Operation.Backspace)

    def intParser[$: P]: P[Int] = P(CharsWhileIn("0-9").!.map(_.toInt))
