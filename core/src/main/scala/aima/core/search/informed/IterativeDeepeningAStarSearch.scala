package aima.core.search.informed

import aima.core.search.{CostNode, Problem, ProblemSearch}

import scala.annotation.tailrec

/**
  * Iterative-deepening A* (section 3.5.3 of the 3rd edition; 3.5.5 in the 4th edition, no pseudocode in the book),
  * as aima-python's iterative_deepening_astar_search: a depth-first search that cuts off the nodes whose
  * f = g + h exceeds a bound, raising the bound at each iteration to the smallest f-value that exceeded it, until a
  * goal is found within the bound. The depth-first search skips the states already on the path, so that it ends on
  * a state space with loops; with an admissible heuristic the solution is optimal.
  *
  * @author Donato Meoli
  */
trait IterativeDeepeningAStarSearch[State, Action] extends ProblemSearch[State, Action, CostNode[State, Action]] {

  type Node = CostNode[State, Action]

  def searchNode(problem: Problem[State, Action], h: State => Double, noAction: Action): Option[Node] = {
    def f(node: Node): Double = node.cost + h(node.state)

    @tailrec def onPath(node: Option[Node], state: State): Boolean = node match {
      case None    => false
      case Some(n) => n.state == state || onPath(n.parent, state)
    }

    // a goal node within the bound, or the smallest f-value above the bound
    def contour(node: Node, bound: Double): Either[Double, Node] =
      if (f(node) > bound) Left(f(node))
      else if (problem.isGoalState(node.state)) Right(node)
      else {
        @tailrec def children(actions: List[Action], minimum: Double): Either[Double, Node] = actions match {
          case Nil => Left(minimum)
          case action :: rest =>
            val child = newChildNode(problem, node, action)
            if (onPath(Some(node), child.state)) children(rest, minimum)
            else
              contour(child, bound) match {
                case found @ Right(_) => found
                case Left(exceeded)   => children(rest, math.min(minimum, exceeded))
              }
        }
        children(problem.actions(node.state), Double.PositiveInfinity)
      }

    val root = CostNode(problem.initialState, 0, noAction, None)

    @tailrec def deepen(bound: Double): Option[Node] = contour(root, bound) match {
      case Right(node)                    => Some(node)
      case Left(next) if next.isInfinite => None
      case Left(next)                     => deepen(next)
    }

    deepen(f(root))
  }

  def search(problem: Problem[State, Action], h: State => Double, noAction: Action): Option[List[Action]] =
    searchNode(problem, h, noAction).map(solution)

  def newChildNode(problem: Problem[State, Action], parent: Node, action: Action): Node = {
    val childState = problem.result(parent.state, action)
    CostNode(
      state = childState,
      cost = parent.cost + problem.stepCost(parent.state, action, childState),
      action = action,
      parent = Some(parent)
    )
  }
}
