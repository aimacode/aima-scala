package aima.core.search.uninformed

import aima.core.search.{Problem, ProblemSearch, StateNode}

import scala.annotation.tailrec
import scala.util.{Failure, Success, Try}

sealed trait DLSResult[Action] {
  def actions: List[Action]
}

final case class Solution[Action](actions: List[Action]) extends DLSResult[Action]
final case class CutOff[Action](actions: List[Action])   extends DLSResult[Action]

/**
  * <pre>
  * function DEPTH-LIMITED-SEARCH(problem, limit) returns a solution, or failure/cutoff
  *   return RECURSIVE-DLS(MAKE-NODE(problem.INITIAL-STATE), problem, limit)
  *
  * function RECURSIVE-DLS(node, problem, limit) returns a solution, or failure/cutoff
  *   if problem.GOAL-TEST(node.STATE) then return SOLUTION(node)
  *   else if limit = 0 then return cutoff
  *   else
  *     cutoff_occurred? &larr; false
  *     for each action in problem.ACTIONS(node.STATE) do
  *       child &larr; CHILD-NODE(problem, node, action)
  *       result &larr; RECURSIVE-DLS(child, problem, limit - 1)
  *       if result = cutoff then cutoff_occurred? &larr; true
  *       else if result &ne; failure then return result
  *     if cutoff_occurred? then return cutoff else return failure
  * </pre>
  *
  * Figure 3.17 (3rd edition; 3.12 in the 4th edition, as an iterative tree-like search).
  *
  * @author Shawn Garner
  * @author Donato Meoli
  */
trait DepthLimitedTreeSearch[State, Action] extends ProblemSearch[State, Action, StateNode[State, Action]] {

  type Node = StateNode[State, Action]

  def search(problem: Problem[State, Action], initialLimit: Int, noAction: Action): Try[DLSResult[Action]] =
    Try {

      def recursiveDLS(node: Node, currentLimit: Int): Try[DLSResult[Action]] =
        Try {
          if (problem.isGoalState(node.state)) {
            Success(Solution(solution(node)))
          } else if (currentLimit <= 0) {
            Success(CutOff(solution(node)))
          } else {
            val childNodes = for {
              action <- problem.actions(node.state)
            } yield newChildNode(problem, node, action)

            // cutoff_occurred? of the book: a cutoff below any child makes the node a cutoff,
            // even if the children searched after it fail
            @tailrec def shortCircuitChildSearch(
                children: List[Node],
                cutOff: Option[CutOff[Action]]
            ): Try[DLSResult[Action]] = {
              children match {
                case Nil =>
                  cutOff match {
                    case Some(c) => Success(c)
                    case None    => Failure[DLSResult[Action]](new Exception("Exhausted child nodes"))
                  }
                case child :: rest =>
                  recursiveDLS(child, currentLimit - 1) match {
                    case result @ Success(Solution(_)) => result
                    case Success(c @ CutOff(_))        => shortCircuitChildSearch(rest, Some(c))
                    case _                             => shortCircuitChildSearch(rest, cutOff)
                  }
              }
            }

            shortCircuitChildSearch(childNodes, None)
          }
        }.flatten

      recursiveDLS(makeNode(problem.initialState, noAction), initialLimit)
    }.flatten

  def makeNode(state: State, noAction: Action): Node = StateNode(state, noAction, None)

  def newChildNode(problem: Problem[State, Action], parent: Node, action: Action): Node = {
    val childState = problem.result(parent.state, action)
    StateNode(childState, action, Some(parent))
  }
}
