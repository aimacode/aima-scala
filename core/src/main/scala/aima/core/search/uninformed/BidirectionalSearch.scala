package aima.core.search.uninformed

import aima.core.search.Problem

import scala.annotation.tailrec

/**
  * Bidirectional search (section 3.4.6 of the 3rd edition, 3.4.5 of the 4th), as aima-java's BidirectionalSearch: two
  * breadth-first searches, one forward from the initial state and one backward from the goal, expand a level each in
  * turn and stop when a state reached by one of them is reached by the other, so that each search goes about half
  * the depth of the solution.
  *
  * The backward search needs the predecessors of a state: they are given by a backward problem whose initial state
  * is the goal and whose results are the states from which a forward action leads to the given one (for a problem
  * with reversible actions, as the route finding in Romania, the same problem from the goal). The actions of the
  * backward half of the path are found back by looking for the forward action leading from each state to the next.
  *
  * @author Donato Meoli
  */
object BidirectionalSearch {

  def search[State, Action](problem: Problem[State, Action], backward: Problem[State, Action]): Option[List[Action]] = {
    val start = problem.initialState
    val goal  = backward.initialState

    // forward: each state reached with the state and action it was reached from;
    // backward: each state reached with the next state on the way to the goal
    type Forward  = Map[State, Option[(State, Action)]]
    type Backward = Map[State, Option[State]]

    def forwardLevel(frontier: List[State], reached: Forward): (List[State], Forward) =
      frontier.foldLeft((List.empty[State], reached)) {
        case ((level, seen), s) =>
          problem.actions(s).foldLeft((level, seen)) {
            case ((lv, sn), a) =>
              val child = problem.result(s, a)
              if (sn.contains(child)) (lv, sn) else (child :: lv, sn.updated(child, Some((s, a))))
          }
      } match { case (level, seen) => (level.reverse, seen) }

    def backwardLevel(frontier: List[State], reached: Backward): (List[State], Backward) =
      frontier.foldLeft((List.empty[State], reached)) {
        case ((level, seen), s) =>
          backward.actions(s).foldLeft((level, seen)) {
            case ((lv, sn), a) =>
              val predecessor = backward.result(s, a)
              if (sn.contains(predecessor)) (lv, sn) else (predecessor :: lv, sn.updated(predecessor, Some(s)))
          }
      } match { case (level, seen) => (level.reverse, seen) }

    @tailrec def forwardPath(s: State, forward: Forward, acc: List[Action]): List[Action] = forward.get(s) match {
      case Some(Some((parent, action))) => forwardPath(parent, forward, action :: acc)
      case _                            => acc
    }

    @tailrec def backwardPath(s: State, backwardReached: Backward, acc: List[Action]): Option[List[Action]] =
      backwardReached.get(s) match {
        case Some(Some(next)) =>
          problem.actions(s).find(a => problem.result(s, a) == next) match {
            case Some(action) => backwardPath(next, backwardReached, action :: acc)
            case None         => None
          }
        case _ => Some(acc.reverse)
      }

    def join(meeting: State, forward: Forward, backwardReached: Backward): Option[List[Action]] =
      backwardPath(meeting, backwardReached, Nil).map(forwardPath(meeting, forward, Nil) ++ _)

    @tailrec def loop(
        forwardFrontier: List[State],
        forward: Forward,
        backwardFrontier: List[State],
        backwardReached: Backward,
        forwardTurn: Boolean
    ): Option[List[Action]] =
      if (forwardFrontier.isEmpty || backwardFrontier.isEmpty) None
      else if (forwardTurn) {
        val (level, updated) = forwardLevel(forwardFrontier, forward)
        level.find(backwardReached.contains) match {
          case Some(meeting) => join(meeting, updated, backwardReached)
          case None          => loop(level, updated, backwardFrontier, backwardReached, forwardTurn = false)
        }
      } else {
        val (level, updated) = backwardLevel(backwardFrontier, backwardReached)
        level.find(forward.contains) match {
          case Some(meeting) => join(meeting, forward, updated)
          case None          => loop(forwardFrontier, forward, level, updated, forwardTurn = true)
        }
      }

    if (start == goal) Some(Nil)
    else loop(List(start), Map(start -> None), List(goal), Map(goal -> None), forwardTurn = true)
  }
}
