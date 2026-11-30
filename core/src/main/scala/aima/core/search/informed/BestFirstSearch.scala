package aima.core.search.informed

import aima.core.search.{CostNode, Problem, ProblemSearch}

import scala.annotation.tailrec
import scala.collection.immutable.TreeSet

/**
  * <pre>
  * function BEST-FIRST-SEARCH(problem, f) returns a solution node or failure
  *   node &larr; NODE(STATE=problem.INITIAL)
  *   frontier &larr; a priority queue ordered by f, with node as an element
  *   reached &larr; a lookup table, with one entry with key problem.INITIAL and value node
  *   while not IS-EMPTY(frontier) do
  *     node &larr; POP(frontier)
  *     if problem.IS-GOAL(node.STATE) then return node
  *     for each child in EXPAND(problem, node) do
  *       s &larr; child.STATE
  *       if s is not in reached or child.PATH-COST &lt; reached[s].PATH-COST then
  *         reached[s] &larr; child
  *         add child to frontier
  *   return failure
  * </pre>
  *
  * Figure 3.7 in the 4th edition (the best-first search of section 3.5 and figure 3.14 of the 3rd edition), as
  * aima-python's best_first_graph_search: uniform-cost search with f = g, greedy best-first search with f = h
  * ([[GreedyBestFirstSearch]]) and A* with f = g + h ([[AStarSearch]]). The evaluation function f may take its
  * values in any ordered type; the nodes with the same f-value come out of the frontier in the order they were
  * added. The tree-like version keeps no table of reached states (section 3.3.3 of the 4th edition).
  *
  * @author Donato Meoli
  */
trait BestFirstSearch[State, Action] extends ProblemSearch[State, Action, CostNode[State, Action]] {

  type Node = CostNode[State, Action]

  def bestFirstSearch[F](problem: Problem[State, Action], f: Node => F, noAction: Action)(
      implicit ordering: Ordering[F]
  ): Option[Node] = bestFirst(problem, f, noAction, treeLike = false)

  def bestFirstTreeSearch[F](problem: Problem[State, Action], f: Node => F, noAction: Action)(
      implicit ordering: Ordering[F]
  ): Option[Node] = bestFirst(problem, f, noAction, treeLike = true)

  private def bestFirst[F](problem: Problem[State, Action], f: Node => F, noAction: Action, treeLike: Boolean)(
      implicit ordering: Ordering[F]
  ): Option[Node] = {
    type Entry = (F, Long, Node)
    val entryOrdering: Ordering[Entry] = Ordering.by[Entry, (F, Long)](entry => (entry._1, entry._2))

    @tailrec def loop(frontier: TreeSet[Entry], reached: Map[State, Node], counter: Long): Option[Node] =
      frontier.headOption match {
        case None                                                  => None
        case Some((_, _, node)) if problem.isGoalState(node.state) => Some(node)
        case Some(entry) =>
          val node = entry._3
          val (updatedFrontier, updatedReached, updatedCounter) =
            problem.actions(node.state).foldLeft((frontier - entry, reached, counter)) {
              case ((fr, re, c), action) =>
                val child = newChildNode(problem, node, action)
                if (treeLike || re.get(child.state).forall(r => child.cost < r.cost))
                  (fr + ((f(child), c, child)), re.updated(child.state, child), c + 1)
                else (fr, re, c)
            }
          loop(updatedFrontier, updatedReached, updatedCounter)
      }

    val root = CostNode(problem.initialState, 0, noAction, None)
    val reached = if (treeLike) Map.empty[State, Node] else Map(root.state -> root)
    loop(TreeSet((f(root), 0L, root))(entryOrdering), reached, 1L)
  }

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
