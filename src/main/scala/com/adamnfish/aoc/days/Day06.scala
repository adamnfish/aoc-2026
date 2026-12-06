package com.adamnfish.aoc.days

import com.adamnfish.aoc.Day
import com.adamnfish.aoc.Utils.Parsing.intParser

import scala.annotation.tailrec

object Day06 extends Day:
  def part1(input: String): String =
    val rawConnections = Parser.parseInputConnections(input)
    val connections = buildConnections(rawConnections)
    val firstRow = buildRow(None, Set.empty, connections, isfinalRow = false)
    val middleIndex = firstRow.size / 2
    val (middleRow, _) =
      (1 to middleIndex).foldLeft((firstRow, firstRow.map(_._1).toSet)) {
        case ((row, seen), _) =>
          val nextRow =
            buildRow(Some(row), seen, connections, isfinalRow = false)
          (nextRow, seen ++ nextRow.map(_._1))
      }
    middleRow(middleIndex)._1.toString

  /** This got quite messy.
    */
  def part2(input: String): String =
    val rawConnections = Parser.parseInputConnections(input)
    val connectionData = buildConnections(rawConnections)
    val grid = buildGrid(connectionData)
    // our target elements before we shift things around
    val originalCoordsOf1 = coordsOf(1, grid)
    val originalCoordsOf2 = coordsOf(2, grid)
    val originalCoordsOf3 = coordsOf(3, grid)
    // find the grid orientation(s) we need
    val (correctOrientation, rowOffset, colOffset) = Orientation.all.flatMap {
      orientation =>
        // find the position of each of the examples and check their relative positions are right
        // having done that, find the "transform" to put the grid in the right place
        val (row1, col1) =
          orientation.convertCoords(grid.size).tupled(originalCoordsOf1)
        val (row2, col2) =
          orientation.convertCoords(grid.size).tupled(originalCoordsOf2)
        val (row3, col3) =
          orientation.convertCoords(grid.size).tupled(originalCoordsOf3)
        val matches =
          row1 - row2 == 47 - 29 &&
            row1 - row3 == 47 - 56 &&
            col1 - col2 == 30 - 59 &&
            col1 - col3 == 30 - 35
        Option.when(matches)((orientation, row1 - 47, col1 - 30))
    }.head // we'll assume there's a correct answer
    // find 2026 in the oriented grid
    val (row, col) = coordsOf(2026, grid)
    // shift the row and col using the orientation and transformation
    val (orientedRow, orientedCol) =
      correctOrientation.convertCoords(grid.size)(row, col)
    val newRow = orientedRow - rowOffset
    val newCol = orientedCol - colOffset
    s"$newRow,$newCol"

  /** Searches the grid for a number, and returns its position.
    */
  def coordsOf(
      n: Int,
      grid: IndexedSeq[IndexedSeq[(Int, Set[Int])]]
  ): (Int, Int) =
    grid.zipWithIndex.find(_._1.exists(_._1 == n)) match
      case Some((rowValues, row)) =>
        val col = rowValues.indexWhere(_._1 == n)
        (row, col)
      case None =>
        throw new IllegalArgumentException(s"Number $n not found in grid")

  /** Resolves connection data to build the grid. This makes lots of assumptions
    * about the input data precisely producing an exact grid!
    */
  def buildGrid(
      connectionData: Map[Int, Set[Int]]
  ): IndexedSeq[IndexedSeq[(Int, Set[Int])]] =
    val firstRow = buildRow(None, Set.empty, connectionData, isfinalRow = false)
    val (finalRow, rows, seen) =
      (1 until firstRow.size - 1).foldLeft(
        (firstRow, IndexedSeq(firstRow), firstRow.map(_._1).toSet)
      ) { case ((row, accRows, seen), _) =>
        val nextRow =
          buildRow(Some(row), seen, connectionData, isfinalRow = false)
        (nextRow, accRows :+ nextRow, seen ++ nextRow.map(_._1))
      }
    val lastRow =
      buildRow(Some(finalRow), seen, connectionData, isfinalRow = true)
    rows :+ lastRow

  /** An evolution of the simple first attempt, that also accommodates part2. We
    * build a row one-by-one by finding a number connected to the previous
    * number and the number that's above it from the previous row.
    *
    * There are some tricky edge cases for the final row, and handling the last
    * number of each row.
    */
  def buildRow(
      maybeAbove: Option[IndexedSeq[(Int, Set[Int])]],
      included: Set[Int], // numbers we've already put in the grid
      connectionData: Map[Int, Set[Int]],
      isfinalRow: Boolean
  ): IndexedSeq[(Int, Set[Int])] = {
    val firstInRow =
      maybeAbove match
        case None =>
          // first row, we can pick any corner (edit: that hasn't been seen, for part2)
          connectionData.find { case (n, connections) =>
            connections.size == 2 && !included.contains(n)
          }.get
        case Some(aboveRow) =>
          // subsequent rows, we pick an edge piece connected to the above row's head that we haven't already used
          val (_, candidates) = aboveRow.head
          candidates.flatMap { candidate =>
            val candidateConnections = connectionData(candidate)
            val expectedSize =
              if (isfinalRow) 2 else 3
            Option.when {
              candidateConnections.size == expectedSize && !included.contains(
                candidate
              )
            } {
              (candidate, candidateConnections)
            }
          }.head // there should be only 1!
    def loop(
        cursor: Int,
        current: (Int, Set[Int]),
        accRow: IndexedSeq[(Int, Set[Int])],
        accIncluded: Set[Int]
    ): IndexedSeq[(Int, Set[Int])] = {
      val (currentNumber, currentCandidates) = current
      // find the element adjacent to current and the new "above" that we have not already included
      val adjacentRequirements =
        maybeAbove.map(above => above(cursor)._1).toSet + currentNumber
      // doesn't account for the final row, but we aren't going to go that far
      val requiredConnectionThreshold =
        if (maybeAbove.isDefined && !isfinalRow) 4
        else 3
      val (nextNumber, nextConnections, isLast) =
        currentCandidates.flatMap { candidate =>
          val candidateConnections = connectionData(candidate)
          val matches =
            adjacentRequirements.subsetOf(candidateConnections) &&
              !accIncluded.contains(candidate) &&
              candidateConnections.size <= requiredConnectionThreshold
          val isLast = candidateConnections.size < requiredConnectionThreshold
          Option.when(matches) {
            (candidate, candidateConnections, isLast)
          }
        }.head

      if (isLast)
        // end of row
        accRow :+ (nextNumber, nextConnections)
      else
        loop(
          cursor + 1,
          (nextNumber, nextConnections),
          accRow :+ (nextNumber, nextConnections),
          accIncluded + nextNumber
        )
    }
    loop(
      1,
      firstInRow,
      IndexedSeq(firstInRow),
      included + firstInRow._1
    )
  }

  /** Build a full (two-sided) description of what is connected to what.
    */
  def buildConnections(
      rawConnection: Iterator[RawConnection]
  ): Map[Int, Set[Int]] = {
    rawConnection.foldLeft(Map.empty[Int, Set[Int]]) { (acc, rawConnection) =>
      // add this number and its connections
      val withNewKey = acc.updatedWith(rawConnection.n) {
        case None           => Some(rawConnection.connectedTo)
        case Some(existing) => Some(existing ++ rawConnection.connectedTo)
      }
      // for each connection, add the connection back to this number
      rawConnection.connectedTo.foldLeft(withNewKey) { (acc, connectedTo) =>
        acc.updatedWith(connectedTo) {
          case None           => Some(Set(rawConnection.n))
          case Some(existing) => Some(existing + rawConnection.n)
        }
      }
    }
  }

  case class Orientation(
      flip: Boolean,
      rotation: Rotation
  ) {

    /** Applies the orientation to a specific location, returning where it would
      * have moved to.
      *
      * Assumes a square grid (we only provide one grid dimension parameter).
      */
    def convertCoords(gridSize: Int)(row: Int, col: Int): (Int, Int) =
      val (flippedRow, flippedCol) =
        if (flip) (row, gridSize - 1 - col)
        else (row, col)
      rotation match
        case Rotation.Original =>
          (flippedRow, flippedCol)
        case Rotation.Quarter =>
          (flippedCol, gridSize - 1 - flippedRow)
        case Rotation.Half =>
          (gridSize - 1 - flippedRow, gridSize - 1 - flippedCol)
        case Rotation.ThreeQuarters =>
          (gridSize - 1 - flippedCol, flippedRow)
  }
  object Orientation:
    /**
     * This produces all 8 possible orientations.
     */
    def all: Seq[Orientation] =
      for {
        flip <- List(true, false)
        rotation <- List(
          Rotation.Original,
          Rotation.Quarter,
          Rotation.Half,
          Rotation.ThreeQuarters
        )
      } yield Orientation(flip, rotation)
  enum Rotation:
    case Original, Quarter, Half, ThreeQuarters

  /** Holds the one-sided representation of a number's connections.
    */
  case class RawConnection(n: Int, connectedTo: Set[Int])

  /** Parses the puzzle input, one line per row.
    *
    * Example line: `6-9,8`
    */
  object Parser:
    import fastparse.*, NoWhitespace.*

    def parseInputConnections(input: String): Iterator[RawConnection] =
      input.trim.linesIterator.map(parseInputLine)

    private def parseInputLine(line: String): RawConnection =
      parse(line.trim, lineParser(using _)) match
        case failure: Parsed.Failure =>
          throw new RuntimeException(
            s"Failed to parse input: ${failure.trace().longMsg}"
          )
        case Parsed.Success(line, _) =>
          line

    private def lineParser[$: P]: P[RawConnection] =
      P(
        (Start ~ intParser ~ "-" ~ intParser.rep(sep = ",") ~ End).map {
          case (n, connectedTo) => RawConnection(n, connectedTo.toSet)
        }
      )
