package aima.core.search.problems

import aima.core.search.Problem

/** The 8-puzzle (section 3.2.1 of the 3rd and 4th edition): the state is the tile of each square of the 3 &times; 3
  * board, row by row, 0 for the blank, and the actions move the blank up, down, left or right.
  *
  * @author Donato Meoli
  */
object EightPuzzle {

  sealed trait Move
  case object MoveUp    extends Move
  case object MoveDown  extends Move
  case object MoveLeft  extends Move
  case object MoveRight extends Move
  case object NoMove    extends Move

  val goal: Vector[Int] = Vector(1, 2, 3, 4, 5, 6, 7, 8, 0)

  private val delta: Map[Move, Int] = Map(MoveUp -> -3, MoveDown -> 3, MoveLeft -> -1, MoveRight -> 1)

  /** Whether the goal can be reached from the state: the number of inversions of the tiles must be even. */
  def isSolvable(state: Vector[Int]): Boolean = {
    val tiles = state.filterNot(_ == 0)
    val inversions = for {
      i <- tiles.indices
      j <- (i + 1) until tiles.size
      if tiles(i) > tiles(j)
    } yield (i, j)
    inversions.size % 2 == 0
  }

  /** The number of misplaced tiles, the heuristic h<sub>1</sub> of section 3.6 of the 3rd edition. */
  def misplacedTiles(goalState: Vector[Int]): Vector[Int] => Double =
    state => state.indices.count(i => state(i) != 0 && state(i) != goalState(i)).toDouble

  /** The sum of the Manhattan distances of the tiles from their goal squares, the heuristic h<sub>2</sub>. */
  def manhattanDistance(goalState: Vector[Int]): Vector[Int] => Double =
    state =>
      state.indices.collect {
        case i if state(i) != 0 =>
          val j = goalState.indexOf(state(i))
          math.abs(i / 3 - j / 3) + math.abs(i % 3 - j % 3)
      }.sum.toDouble

  final class EightPuzzleProblem(val initialState: Vector[Int], val goalState: Vector[Int] = goal)
      extends Problem[Vector[Int], Move] {

    def blank(state: Vector[Int]): Int = state.indexOf(0)

    def actions(state: Vector[Int]): List[Move] = {
      val b = blank(state)
      List(MoveUp, MoveDown, MoveLeft, MoveRight).filter {
        case MoveUp    => b >= 3
        case MoveDown  => b < 6
        case MoveLeft  => b % 3 != 0
        case MoveRight => b % 3 != 2
        case NoMove    => false
      }
    }

    def result(state: Vector[Int], action: Move): Vector[Int] = delta.get(action) match {
      case None => state
      case Some(d) =>
        val b = blank(state)
        state.updated(b, state(b + d)).updated(b + d, 0)
    }

    def isGoalState(state: Vector[Int]): Boolean = state == goalState

    def stepCost(state: Vector[Int], action: Move, childPrime: Vector[Int]): Int = 1
  }
}
