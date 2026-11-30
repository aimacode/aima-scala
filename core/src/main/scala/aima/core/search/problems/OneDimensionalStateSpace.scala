package aima.core.search.problems

import aima.core.search.api.OnlineSearchProblem

/** The one-dimensional state space of figure 4.23 of the 3rd edition (4.22 of the 4th), as aima-python's
  * one_dim_state_space: six states in a row, numbered 1 to 6 from left to right, where an agent moves left or right
  * at cost 1, with the cost estimates of the figure, on which LRTA* is shown to escape a local minimum.
  *
  * @author Donato Meoli
  */
object OneDimensionalStateSpace {

  sealed trait OneDimAction
  case object GoLeft  extends OneDimAction
  case object GoRight extends OneDimAction
  case object Stop    extends OneDimAction

  val states: List[Int] = (1 to 6).toList

  /** The state each action leads to, the moves to the right first, as in aima-python. */
  val transitions: Map[Int, List[(OneDimAction, Int)]] = states.map { s =>
    s -> (List(GoRight -> (s + 1), GoLeft -> (s - 1)): List[(OneDimAction, Int)]).filter {
      case (_, next) => next >= 1 && next <= 6
    }
  }.toMap

  /** The cost estimates h of the figure. */
  val leastCosts: Map[Int, Double] = Map(1 -> 8.0, 2 -> 9.0, 3 -> 2.0, 4 -> 2.0, 5 -> 4.0, 6 -> 3.0)

  def result(state: Int, action: OneDimAction): Int =
    transitions(state).collectFirst { case (a, next) if a == action => next }.getOrElse(state)

  /** The online search problem of reaching the goal state in this space. */
  final class OneDimensionalProblem(val goal: Int) extends OnlineSearchProblem[OneDimAction, Int] {
    def actions(s: Int): List[OneDimAction] = transitions(s).map(_._1)
    def isGoalState(s: Int): Boolean        = s == goal
    def stepCost(s: Int, a: OneDimAction, sPrime: Int): Double = 1.0
  }
}
