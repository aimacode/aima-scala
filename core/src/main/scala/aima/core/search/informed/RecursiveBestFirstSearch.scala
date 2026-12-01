package aima.core.search.informed

import aima.core.search.{HeuristicsNode, Problem, ProblemSearch}
import Ordering.Double.TotalOrdering

import scala.annotation.tailrec
import scala.reflect.ClassTag

sealed trait RBFSearchResult
final case class Solution[Action](actions: List[Action]) extends RBFSearchResult
final case class SearchFailure(updatedFCost: Double)     extends RBFSearchResult

/**
  * <pre>
  * function RECURSIVE-BEST-FIRST-SEARCH(problem) returns a solution, or failure
  *   return RBFS(problem, MAKE-NODE(problem.INITIAL-STATE), &infin;)
  *
  * function RBFS(problem, node, f_limit) returns a solution, or failure and a new f-cost limit
  *   if problem.GOAL-TEST(node.STATE) then return SOLUTION(node)
  *   successors &larr; []
  *   for each action in problem.ACTIONS(node.STATE) do
  *     add CHILD-NODE(problem, node, action) into successors
  *   if successors is empty then return failure, &infin;
  *   for each s in successors do // update f with value from previous search, if any
  *     s.f &larr; max(s.g + s.h, node.f)
  *   loop do
  *     best &larr; the lowest f-value node in successors
  *     if best.f &gt; f_limit then return failure, best.f
  *     alternative &larr; the second-lowest f-value among successors
  *     result, best.f &larr; RBFS(problem, best, min(f_limit, alternative))
  *     if result &ne; failure then return result
  * </pre>
  *
  * Figure 3.26 (3rd edition; 3.22 in the 4th edition).
  *
  * @author Shawn Garner
  * @author Donato Meoli
  */
trait RecursiveBestFirstSearch[State, Action] extends ProblemSearch[State, Action, HeuristicsNode[State, Action]] {
  implicit val sCT: ClassTag[State]
  implicit val aCT: ClassTag[Action]

  type Node      = HeuristicsNode[State, Action]
  type Heuristic = Node => Double

  def search(problem: Problem[State, Action], noAction: Action, h: Heuristic): RBFSearchResult = {
    def rbfs(node: Node, fLimit: Double): RBFSearchResult = {
      if (problem.isGoalState(node.state))
        Solution(solution(node))
      else {
        val successors = for {
          action <- problem.actions(node.state)
        } yield {
          val child  = newChildNode(problem, node, action)
          val hValue = h(child)
          child.copy(hValue = Some(hValue), fValue = Some(math.max(child.gValue + hValue, f(node))))
        }

        @tailrec def loop(successors: List[Node]): RBFSearchResult =
          successors.sortBy(f) match {
            case Nil                          => SearchFailure(Double.PositiveInfinity)
            case best :: _ if f(best) > fLimit => SearchFailure(f(best))
            case best :: rest =>
              val alternative = rest.headOption.map(f).getOrElse(Double.PositiveInfinity)
              rbfs(best, math.min(fLimit, alternative)) match {
                case s: Solution[Action] @unchecked => s
                case SearchFailure(updatedFValue)   => loop(best.copy(fValue = Some(updatedFValue)) :: rest)
              }
          }

        loop(successors)
      }
    }

    rbfs(makeNode(problem.initialState, noAction, h), Double.PositiveInfinity)
  }

  private def f(node: Node): Double = node.fValue.getOrElse(Double.PositiveInfinity)

  def newChildNode(problem: Problem[State, Action], parent: Node, action: Action): Node = {
    val childState = problem.result(parent.state, action)
    val stepCost   = problem.stepCost(parent.state, action, childState)
    HeuristicsNode(childState, parent.gValue + stepCost, None, None, action, Some(parent))
  }

  def makeNode(state: State, noAction: Action, h: Heuristic): Node = {
    val basic          = HeuristicsNode(state = state, gValue = 0, hValue = None, fValue = None, noAction, None)
    val hValue: Double = h(basic)
    val fValue: Double = basic.gValue + hValue
    basic.copy(hValue = Some(hValue), fValue = Some(fValue))
  }
}
