package com.adamnfish.aoc.days

import com.adamnfish.aoc.Day

import scala.collection.immutable.SortedSet

object Day03 extends Day:
  /** Get all row pairs, and check for a complete square by looking for the
    * other corners.
    */
  def part1(input: String): String =
    val trees = buildTreeData(input)
    trees
      .map { case (rowIndex, cols) =>
        cols.subsets(2).count { ss =>
          // we know there are two elements in each pair, `head` and `last` get them
          checkForSquare(rowIndex, ss.head, ss.last, trees)
        }
      }
      .sum
      .toString

  /** Gets all the trees, arranged as a set of cols in each row
    */
  def buildTreeData(input: String): Map[Int, SortedSet[Int]] =
    input.trim.linesIterator.zipWithIndex.map { case (line, rowIndex) =>
      val cols = line.zipWithIndex.collect { case ('#', columnIndex) =>
        columnIndex
      }
      (rowIndex, SortedSet.from(cols))
    }.toMap

  /** Checks if a square exists in the data with top corners at (rowIndex, left)
    * and (rowIndex, right).
    */
  def checkForSquare(
      rowIndex: Int,
      left: Int,
      right: Int,
      treeData: Map[Int, SortedSet[Int]]
  ): Boolean =
    val sideLength = right - left
    val bottomLeftExists = treeData
      .getOrElse(rowIndex + sideLength, SortedSet.empty[Int])
      .contains(left)
    val bottomRightExists = treeData
      .getOrElse(rowIndex + sideLength, SortedSet.empty[Int])
      .contains(right)
    bottomLeftExists && bottomRightExists

  /** Alas, we'll need a different approach here.
    */
  def part2(input: String): String = {
    val trees = buildTreeData2(input)
    trees
      .subsets(2) // get all (sorted) pairs
      // count the pairs where we have a square
      .count { pair =>
        isSquareForPair(pair.head, pair.last, trees)
      }
      .toString
  }

  /** Build a different tree representation for part 2, sadly.
    */
  def buildTreeData2(input: String): SortedSet[Coord] = {
    input.trim.linesIterator.zipWithIndex
      .flatMap { case (line, rowIndex) =>
        line.zipWithIndex.collect { case ('#', columnIndex) =>
          Coord(rowIndex, columnIndex)
        }
      }
      .to(SortedSet)
  }

  /** Find the square built from these two "top" points.
    *
    * To avoid duplicate squares, we make a unique square from this pair by
    * considering these two points as the top row, rotated clockwise by up to 90
    * degrees
    */
  def isSquareForPair(
      t1: Coord,
      t2: Coord,
      treeData: Set[Coord]
  ): Boolean = {
    val keyEdge = t2 - t1
    val rotatedEdge = keyEdge.rotateQuarterTurnClockwise
    val t3 = t1 + rotatedEdge
    val t4 = t2 + rotatedEdge
    // we need the > 0 check to remove duplicate squares
    // rows are already taken care of by the creation of the ordered set
    keyEdge.col > 0 && treeData.contains(t3) && treeData.contains(t4)
  }

  // 0, 0 is top left (first char of input)
  case class Coord(row: Int, col: Int):
    infix def +(other: Coord) = Coord(row + other.row, col + other.col)
    infix def -(other: Coord) = Coord(row - other.row, col - other.col)

    def rotateQuarterTurnClockwise: Coord = Coord(col, -row)
  object Coord:
    given Ordering[Coord] = Ordering.by(c => (c.row, c.col))
