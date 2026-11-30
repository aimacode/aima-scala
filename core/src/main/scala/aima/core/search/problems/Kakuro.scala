package aima.core.search.problems

import aima.core.search.csp.{Constraint, NaryCSP}

/** A cell of a Kakuro grid. */
sealed trait KakuroCell

/** A cell that is neither to fill nor a clue. */
case object Blocked extends KakuroCell

/** A cell to fill with a digit. */
case object Blank extends KakuroCell

/** A clue: the sum of the run of cells below it, and of the run of cells to its right. */
final case class Clue(down: Option[Int], right: Option[Int]) extends KakuroCell

/** Kakuro puzzles as n-ary CSPs: each blank cell is a variable with domain 1 to 9, and each run of cells, down or to
  * the right of a clue, has all different digits that sum to the clue.
  *
  * From aima-python's csp.py (Kakuro, kakuro1 to kakuro4), after Poole and Mackworth, Artificial Intelligence:
  * Foundations of Computational Agents (2nd edition, 2017), exercise 4.5.
  *
  * @author Donato Meoli
  */
object Kakuro {

  /** The name of the variable of the cell in the row and column. */
  def cell(row: Int, col: Int): String = {
    def pad(n: Int): String = if (n < 10) s"0$n" else n.toString
    s"X${pad(row)}${pad(col)}"
  }

  def apply(puzzle: List[List[KakuroCell]]): NaryCSP[String, Int] = {
    val grid = puzzle.map(_.toVector).toVector

    val variables = for {
      (line, i)  <- puzzle.zipWithIndex
      (Blank, j) <- line.zipWithIndex
    } yield cell(i, j)

    def run(cells: List[(Int, Int)]): List[String] =
      cells.takeWhile { case (i, j) => grid(i)(j) == Blank }.map { case (i, j) => cell(i, j) }

    def constraints(scope: List[String], sum: Int): List[Constraint[String, Int]] =
      if (scope.isEmpty) Nil else List(Constraint.sum(scope, sum), Constraint.allDiff[String, Int](scope))

    val all = for {
      (line, i)             <- puzzle.zipWithIndex
      (Clue(down, right), j) <- line.zipWithIndex
      constraint <- down.toList.flatMap(d => constraints(run((i + 1 until grid.size).toList.map(k => (k, j))), d)) ++
        right.toList.flatMap(r => constraints(run((j + 1 until grid(i).size).toList.map(k => (i, k))), r))
    } yield constraint

    NaryCSP(variables, variables.map(v => v -> (1 to 9).toList).toMap, all)
  }

  private val B: KakuroCell = Blocked
  private val W: KakuroCell = Blank

  private def d(n: Int): KakuroCell         = Clue(Some(n), None)
  private def r(n: Int): KakuroCell         = Clue(None, Some(n))
  private def dr(d: Int, r: Int): KakuroCell = Clue(Some(d), Some(r))

  /** aima-python's kakuro1. */
  val kakuro1: List[List[KakuroCell]] = List(
    List(B, B, B, d(6), d(3)),
    List(B, d(4), dr(3, 3), W, W),
    List(r(10), W, W, W, W),
    List(r(3), W, W, B, B)
  )

  /** aima-python's kakuro2. */
  val kakuro2: List[List[KakuroCell]] = List(
    List(B, d(10), d(13), B),
    List(r(3), W, W, d(13)),
    List(r(12), W, W, W),
    List(r(21), W, W, W)
  )

  /** aima-python's kakuro3. */
  val kakuro3: List[List[KakuroCell]] = List(
    List(B, d(17), d(28), B, d(42), d(22)),
    List(r(9), W, W, dr(31, 14), W, W),
    List(r(20), W, W, W, W, W),
    List(B, r(30), W, W, W, W),
    List(B, dr(22, 24), W, W, W, B),
    List(r(25), W, W, W, W, d(11)),
    List(r(20), W, W, W, W, W),
    List(r(14), W, W, r(17), W, W)
  )

  /** aima-python's kakuro4. */
  val kakuro4: List[List[KakuroCell]] = List(
    List(B, B, B, B, B, d(4), d(24), d(11), B, B, B, d(11), d(17), B, B),
    List(B, B, B, d(17), dr(11, 12), W, W, W, B, B, dr(24, 10), W, W, d(11), B),
    List(B, d(4), dr(16, 26), W, W, W, W, W, B, r(20), W, W, W, W, d(16)),
    List(r(20), W, W, W, W, dr(24, 13), W, W, d(16), r(12), W, W, dr(23, 10), W, W),
    List(r(10), W, W, dr(24, 12), W, W, dr(16, 5), W, W, dr(16, 30), W, W, W, W, W),
    List(B, B, dr(3, 26), W, W, W, W, r(12), W, W, d(4), dr(16, 14), W, W, B),
    List(B, r(8), W, W, r(15), W, W, dr(34, 26), W, W, W, W, W, B, B),
    List(B, r(11), W, W, d(3), d(17), r(14), W, W, r(8), W, W, d(7), d(17), B),
    List(B, B, B, dr(23, 10), W, W, dr(3, 9), W, W, d(4), d(23), r(13), W, W, B),
    List(B, B, dr(10, 26), W, W, W, W, W, r(7), W, W, dr(30, 9), W, W, B),
    List(B, dr(17, 11), W, W, d(11), dr(24, 8), W, W, dr(11, 21), W, W, W, W, d(16), d(17)),
    List(r(29), W, W, W, W, W, r(7), W, W, dr(23, 14), W, W, dr(3, 17), W, W),
    List(r(10), W, W, dr(3, 10), W, W, B, r(8), W, W, dr(4, 25), W, W, W, W),
    List(B, r(16), W, W, W, W, B, r(23), W, W, W, W, W, B, B),
    List(B, B, r(6), W, W, B, B, r(15), W, W, W, B, B, B, B)
  )
}
