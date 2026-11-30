package aima.core.search.informed

import aima.core.search.Problem
import scala.math.Ordering.Double.TotalOrdering

/**
  * Greedy best-first search (section 3.5.1 of the 3rd edition; 3.5.1 in the 4th edition): [[BestFirstSearch]] with
  * the evaluation function f(n) = h(n), which expands first the node that looks closest to the goal.
  *
  * @author Donato Meoli
  */
trait GreedyBestFirstSearch[State, Action] extends BestFirstSearch[State, Action] {

  def search(problem: Problem[State, Action], h: State => Double, noAction: Action): Option[List[Action]] =
    bestFirstSearch(problem, (node: Node) => h(node.state), noAction).map(solution)

  def treeSearch(problem: Problem[State, Action], h: State => Double, noAction: Action): Option[List[Action]] =
    bestFirstTreeSearch(problem, (node: Node) => h(node.state), noAction).map(solution)
}
