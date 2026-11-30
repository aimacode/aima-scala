package aima.core.search.problems

import aima.core.search.Problem

/** Shortest-path finding on a grid, as aima-python's GridProblem: the states are the cells (x, y) with x from 0 to
  * width - 1 and y from 0 to height - 1, and an action steps to the neighboring cell in a direction, if that cell is
  * on the grid and is not an obstacle. Every step costs 1, and the Manhattan distance to the goal is an admissible
  * heuristic when the moves are the four of [[PeakFindingProblem.directions4]].
  *
  * @author Donato Meoli
  */
final class GridProblem(
    val initialState: (Int, Int),
    val goal: (Int, Int),
    val width: Int,
    val height: Int,
    val obstacles: Set[(Int, Int)] = Set.empty,
    val directions: List[(String, (Int, Int))] = PeakFindingProblem.directions4
) extends Problem[(Int, Int), String] {

  private val moves: Map[String, (Int, Int)] = directions.toMap

  /** Whether the cell is on the grid and is not an obstacle. */
  def passable(cell: (Int, Int)): Boolean =
    cell._1 >= 0 && cell._1 < width && cell._2 >= 0 && cell._2 < height && !obstacles.contains(cell)

  def actions(state: (Int, Int)): List[String] = directions.collect {
    case (name, (dx, dy)) if passable((state._1 + dx, state._2 + dy)) => name
  }

  def result(state: (Int, Int), action: String): (Int, Int) = {
    val (dx, dy) = moves(action)
    (state._1 + dx, state._2 + dy)
  }

  def isGoalState(state: (Int, Int)): Boolean = state == goal

  def stepCost(state: (Int, Int), action: String, childPrime: (Int, Int)): Int = 1

  /** The Manhattan distance from the cell to the goal. */
  def manhattanDistance(state: (Int, Int)): Double =
    (math.abs(state._1 - goal._1) + math.abs(state._2 - goal._2)).toDouble
}
