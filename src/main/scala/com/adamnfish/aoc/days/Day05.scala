package com.adamnfish.aoc.days

import com.adamnfish.aoc.Day

import scala.annotation.tailrec

object Day05 extends Day:
  def part1(input: String): String =
    val operations = Parser.parseLine(input)
    findReachableNumbers(operations, Some(3), evaluate).sum.toString

  def part2(input: String): String =
    val operations = Parser.parseLine(input)
    findReachableNumbers(operations, None, evaluate2).sum.toString

  /** Applies all operations to 0, and continues applying all operations to all
    * discovered numbers until:
    *   - we hit the optional "max depth" (part 1)
    *   - we have found all possible numbers (part 2)
    * Returns all the numbers that were discovered (including 0).
    *
    * This is a re-write that solves part 1 using part 2's (more general) logic.
    */
  def findReachableNumbers(
      operations: Seq[Operation],
      maxDepth: Option[Int],
      evaluator: (Int, Operation) => Int
  ): Set[Int] =
    @tailrec
    def loop(
        allReachableNumbers: Set[Int],
        mostRecentLayer: Set[Int],
        depth: Int
    ): Set[Int] =
      val discovered: Set[Int] = mostRecentLayer.foldLeft(Set.empty[Int]) {
        case (discoveries, n) =>
          operations.foldLeft(discoveries) { case (innerAcc, op) =>
            innerAcc + evaluator(n, op)
          }
      }
      val newlyDiscovered = discovered -- allReachableNumbers
      if (newlyDiscovered.isEmpty || maxDepth.contains(depth))
        allReachableNumbers
      else
        val newAllReachableNumbers = allReachableNumbers ++ newlyDiscovered
        loop(newAllReachableNumbers, newlyDiscovered, depth + 1)
    loop(Set(0), Set(0), 0)

  /** Applies a button press to the current number.
    */
  def evaluate(n: Int, operation: Operation): Int =
    operation match
      case Operation.Append(app)       => (n.toString + app.toString).toInt
      case Operation.Multiply(by)      => n * by
      case Operation.Divide(by)        => n / by
      case Operation.Octal             => n.toOctalString.toInt
      case Operation.Replace(from, to) =>
        n.toString.replace(from.toString, to.toString).toInt
      case Operation.Backspace =>
        n / 10

  /** A version of the above that ignores results that go beyond 4 digits.
    */
  def evaluate2(n: Int, operation: Operation): Int =
    val result = evaluate(n, operation)
    if (result > 9999) n
    else result

  enum Operation:
    case Append(n: Int)
    case Multiply(by: Int)
    case Divide(by: Int)
    case Replace(from: Int, to: Int)
    case Octal
    case Backspace

  /** Parses button operations from the puzzle's string format.
    *
    * Example: `[9] [*9] [/2] [1->9] [oct] [bksp]`
    */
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
