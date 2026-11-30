package aima.core.search.problems

import aima.core.search.csp.CSP

/** Sudoku as a binary CSP (section 6.2.6 of the 3rd edition, 6.2.6 of the 4th): the 81 cells, numbered row by row
  * from 0, take the digits 1 to 9, and two cells of the same row, column or 3x3 box take different digits.
  *
  * From aima-python's csp.py (Sudoku, easy1, harder1).
  *
  * @author Donato Meoli
  */
object Sudoku {

  val cells: List[Int] = (0 until 81).toList

  private def unitsOf(cell: Int): List[Int] = {
    val (row, col) = (cell / 9, cell % 9)
    val (boxRow, boxCol) = (row / 3 * 3, col / 3 * 3)
    val box = for {
      r <- (boxRow until boxRow + 3).toList
      c <- (boxCol until boxCol + 3).toList
    } yield r * 9 + c
    ((0 until 9).toList.map(c => row * 9 + c) ++ (0 until 9).toList.map(r => r * 9 + col) ++ box).distinct
  }

  val neighbors: Map[Int, List[Int]] = cells.map(cell => cell -> unitsOf(cell).filter(_ != cell)).toMap

  /** The Sudoku of a grid of 81 characters, row by row: a digit 1 to 9 for a filled cell, '.' or '0' for an empty
    * one; the other characters are ignored.
    */
  def apply(grid: String): CSP[Int, Int] = {
    val squares = grid.toList.filter(c => c == '.' || c.isDigit)
    require(squares.size == 81, s"Not a Sudoku grid: $grid")
    val domains = cells.zip(squares).map {
      case (cell, c) if c >= '1' && c <= '9' => cell -> List(c - '0')
      case (cell, _)                         => cell -> (1 to 9).toList
    }.toMap
    CSP[Int, Int](cells, domains, neighbors, (_, a, _, b) => a != b)
  }

  val easy1: String   = "..3.2.6..9..3.5..1..18.64....81.29..7.......8..67.82....26.95..8..2.3..9..5.1.3.."
  val harder1: String = "4173698.5.3..........7......2.....6.....8.4......1.......6.3.7.5..2.....1.4......"
}
