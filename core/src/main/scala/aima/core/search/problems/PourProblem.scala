package aima.core.search.problems

import aima.core.search.Problem

/** The water-jug problem, as aima-python's PourProblem: the state is the level of water in each jug, and the actions
  * fill a jug to its capacity, dump it, or pour it into another jug until the first is empty or the second is full.
  * The goal is to have one of the goal levels in some jug.
  *
  * @author Donato Meoli
  */
object PourProblem {

  sealed trait PourAction
  final case class Fill(jug: Int)           extends PourAction
  final case class Dump(jug: Int)           extends PourAction
  final case class Pour(from: Int, to: Int) extends PourAction
  case object NoPour                        extends PourAction

  final class WaterJugsProblem(val initialState: Vector[Int], val goals: Set[Int], val capacities: Vector[Int])
      extends Problem[Vector[Int], PourAction] {

    def actions(state: Vector[Int]): List[PourAction] = {
      val jugs = state.indices.toList
      val fills: List[PourAction] = jugs.filter(i => state(i) != capacities(i)).map(i => Fill(i))
      val dumps: List[PourAction] = jugs.filter(i => state(i) != 0).map(i => Dump(i))
      val pours: List[PourAction] = for { i <- jugs; j <- jugs if i != j } yield Pour(i, j)
      fills ++ dumps ++ pours
    }

    def result(state: Vector[Int], action: PourAction): Vector[Int] = action match {
      case Fill(i) => state.updated(i, capacities(i))
      case Dump(i) => state.updated(i, 0)
      case Pour(i, j) =>
        val total = state(i) + state(j)
        if (total <= capacities(j)) state.updated(i, 0).updated(j, total)
        else state.updated(i, total - capacities(j)).updated(j, capacities(j))
      case NoPour => state
    }

    def isGoalState(state: Vector[Int]): Boolean = state.exists(goals.contains)

    def stepCost(state: Vector[Int], action: PourAction, childPrime: Vector[Int]): Int = 1
  }
}
