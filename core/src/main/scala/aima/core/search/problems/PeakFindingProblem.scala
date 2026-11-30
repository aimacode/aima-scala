package aima.core.search.problems

import aima.core.search.Problem

/** The problem of finding the highest peak of a grid, for the local search of chapter 4: the state is a square
  * (row, column), the actions move to a neighboring square of the grid, and the value of a state is the number in its
  * square. It has no goal: local search looks for a maximum of the value.
  *
  * @author Donato Meoli
  */
final class PeakFindingProblem(
    val initialState: (Int, Int),
    val grid: Vector[Vector[Double]],
    val directions: List[(String, (Int, Int))] = PeakFindingProblem.directions4
) extends Problem[(Int, Int), String] {

  private val moves: Map[String, (Int, Int)] = directions.toMap

  def actions(state: (Int, Int)): List[String] = directions.collect {
    case (name, (dx, dy)) if inside((state._1 + dx, state._2 + dy)) => name
  }

  def result(state: (Int, Int), action: String): (Int, Int) = {
    val (dx, dy) = moves(action)
    (state._1 + dx, state._2 + dy)
  }

  def isGoalState(state: (Int, Int)): Boolean = false

  def stepCost(state: (Int, Int), action: String, childPrime: (Int, Int)): Int = 1

  def value(state: (Int, Int)): Double = grid(state._1)(state._2)

  def inside(state: (Int, Int)): Boolean =
    state._1 >= 0 && state._1 < grid.size && state._2 >= 0 && state._2 < grid(state._1).size
}

object PeakFindingProblem {

  /** West, north, east and south, in the order of aima-python. */
  val directions4: List[(String, (Int, Int))] =
    List("W" -> (-1 -> 0), "N" -> (0 -> 1), "E" -> (1 -> 0), "S" -> (0 -> -1))

  /** The four directions and the four diagonals. */
  val directions8: List[(String, (Int, Int))] =
    directions4 ++ List("NW" -> (-1 -> 1), "NE" -> (1 -> 1), "SE" -> (1 -> -1), "SW" -> (-1 -> -1))

  def apply(initialState: (Int, Int), grid: List[List[Int]]): PeakFindingProblem =
    new PeakFindingProblem(initialState, grid.map(_.map(_.toDouble).toVector).toVector)
}
