package aima.core.search.problems

import aima.core.search.Problem

/** The incremental formulation of the n-queens problem (section 3.2.1 of the 3rd and 4th edition): the state is the
  * row of the queen of each column, -1 for the columns still empty, which are filled from left to right; the actions
  * of a state are the rows of the leftmost empty column that no queen attacks. The action -1 is the action of no
  * action of the root node.
  *
  * @author Donato Meoli
  */
final class NQueensProblem(val n: Int) extends Problem[Vector[Int], Int] {

  val noAction: Int = -1

  def initialState: Vector[Int] = Vector.fill(n)(-1)

  def actions(state: Vector[Int]): List[Int] = state.indexOf(-1) match {
    case -1     => Nil
    case column => (0 until n).toList.filterNot(row => isConflicted(state, row, column))
  }

  def result(state: Vector[Int], action: Int): Vector[Int] = state.updated(state.indexOf(-1), action)

  def stepCost(state: Vector[Int], action: Int, childPrime: Vector[Int]): Int = 1

  def isGoalState(state: Vector[Int]): Boolean =
    !state.contains(-1) && state.indices.forall(column => !isConflicted(state, state(column), column))

  /** Whether a queen in row and column would be attacked by a queen of a column on its left. */
  def isConflicted(state: Vector[Int], row: Int, column: Int): Boolean =
    (0 until column).exists { c =>
      val r = state(c)
      r == row || r - c == row - column || r + c == row + column
    }
}
