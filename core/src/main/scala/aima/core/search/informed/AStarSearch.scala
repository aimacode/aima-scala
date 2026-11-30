package aima.core.search.informed

import aima.core.search.Problem
import scala.math.Ordering.Double.TotalOrdering

/**
  * A* search (section 3.5.2 of the 3rd edition; 3.5.2 in the 4th edition): [[BestFirstSearch]] with the evaluation
  * function f(n) = g(n) + h(n), the cost of the path to n plus the estimated cost from n to the goal. With an
  * admissible heuristic the tree-like search is optimal; with a consistent one, the graph search too.
  *
  * @author Donato Meoli
  */
trait AStarSearch[State, Action] extends BestFirstSearch[State, Action] {

  def searchNode(problem: Problem[State, Action], h: State => Double, noAction: Action): Option[Node] =
    bestFirstSearch(problem, (node: Node) => node.cost + h(node.state), noAction)

  def search(problem: Problem[State, Action], h: State => Double, noAction: Action): Option[List[Action]] =
    searchNode(problem, h, noAction).map(solution)

  def treeSearch(problem: Problem[State, Action], h: State => Double, noAction: Action): Option[List[Action]] =
    bestFirstTreeSearch(problem, (node: Node) => node.cost + h(node.state), noAction).map(solution)
}
