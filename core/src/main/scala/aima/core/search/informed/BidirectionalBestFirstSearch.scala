package aima.core.search.informed

import aima.core.search.{CostNode, Problem, ProblemSearch}
import scala.math.Ordering.Double.TotalOrdering

import scala.annotation.tailrec
import scala.collection.immutable.TreeSet

/** One direction of a bidirectional search: its frontier, ordered by f-value and then by insertion, and its table
  * of reached states.
  *
  * @author Donato Meoli
  */
final case class BiBFHalf[State, Action](
    problem: Problem[State, Action],
    f: CostNode[State, Action] => Double,
    frontier: TreeSet[(Double, Long, CostNode[State, Action])],
    reached: Map[State, CostNode[State, Action]]
)

/**
  * <pre>
  * function BIBF-SEARCH(problem<sub>F</sub>, f<sub>F</sub>, problem<sub>B</sub>, f<sub>B</sub>) returns a solution node, or failure
  *   node<sub>F</sub> &larr; NODE(problem<sub>F</sub>.INITIAL)   // Node for a start state
  *   node<sub>B</sub> &larr; NODE(problem<sub>B</sub>.INITIAL)   // Node for a goal state
  *   frontier<sub>F</sub> &larr; a priority queue ordered by f<sub>F</sub>, with node<sub>F</sub> as an element
  *   frontier<sub>B</sub> &larr; a priority queue ordered by f<sub>B</sub>, with node<sub>B</sub> as an element
  *   reached<sub>F</sub> &larr; a lookup table, with one key node<sub>F</sub>.STATE and value node<sub>F</sub>
  *   reached<sub>B</sub> &larr; a lookup table, with one key node<sub>B</sub>.STATE and value node<sub>B</sub>
  *   solution &larr; failure
  *   while not TERMINATED(solution, frontier<sub>F</sub>, frontier<sub>B</sub>) do
  *     if f<sub>F</sub>(TOP(frontier<sub>F</sub>)) &lt; f<sub>B</sub>(TOP(frontier<sub>B</sub>)) then
  *       solution &larr; PROCEED(F, problem<sub>F</sub>, frontier<sub>F</sub>, reached<sub>F</sub>, reached<sub>B</sub>, solution)
  *     else solution &larr; PROCEED(B, problem<sub>B</sub>, frontier<sub>B</sub>, reached<sub>B</sub>, reached<sub>F</sub>, solution)
  *   return solution
  *
  * function PROCEED(dir, problem, frontier, reached, reached<sub>2</sub>, solution) returns a solution
  *   // Expand node on frontier; check against the other frontier in reached<sub>2</sub>.
  *   // The variable "dir" is the direction: either F for forward or B for backward.
  *   node &larr; POP(frontier)
  *   for each child in EXPAND(problem, node) do
  *     s &larr; child.STATE
  *     if s not in reached or PATH-COST(child) &lt; PATH-COST(reached[s]) then
  *       reached[s] &larr; child
  *       add child to frontier
  *       if s is in reached<sub>2</sub> then
  *         solution<sub>2</sub> &larr; JOIN-NODES(dir, child, reached<sub>2</sub>[s])
  *         if PATH-COST(solution<sub>2</sub>) &lt; PATH-COST(solution) then
  *           solution &larr; solution<sub>2</sub>
  *   return solution
  * </pre>
  *
  * Figure 3.14 in the 4th edition (not in the 3rd edition).
  *
  * The backward problem must have the goal as its initial state and the reversed actions of the forward problem: the
  * backward half of a solution is turned into forward actions by JOIN-NODES, which looks for the forward action
  * leading from each state to the next one. TERMINATED stops when a frontier is empty, or when the cost of the
  * solution is not above a lower bound on the cost of any solution still to be found, that is, the larger of the two
  * lowest f-values and of the sum of the two lowest path costs on the frontiers; this requires f<sub>F</sub> and
  * f<sub>B</sub> not to overestimate the cost of a solution through a node (e.g., the path cost, which makes the
  * search a bidirectional uniform-cost search, or the path cost plus an admissible heuristic).
  */
trait BidirectionalBestFirstSearch[State, Action] extends ProblemSearch[State, Action, CostNode[State, Action]] {

  type Node               = CostNode[State, Action]
  type EvaluationFunction = Node => Double

  private type Frontier = TreeSet[(Double, Long, Node)]
  private type Meeting  = (Node, Node) // a forward and a backward node with the same state

  private type Half     = BiBFHalf[State, Action]

  private val frontierOrdering: Ordering[(Double, Long, Node)] =
    Ordering.by[(Double, Long, Node), (Double, Long)](entry => (entry._1, entry._2))

  def search(
      problemF: Problem[State, Action],
      fF: EvaluationFunction,
      problemB: Problem[State, Action],
      fB: EvaluationFunction,
      noAction: Action
  ): Option[List[Action]] = {
    def cost(meeting: Meeting): Int = meeting._1.cost + meeting._2.cost

    def best(solution: Option[Meeting], solution2: Option[Meeting]): Option[Meeting] =
      (solution.toList ++ solution2.toList).minByOption(cost)

    def half(problem: Problem[State, Action], f: EvaluationFunction, counter: Long): Half = {
      val node = CostNode(problem.initialState, 0, noAction, None)
      BiBFHalf(problem, f, TreeSet((f(node), counter, node))(frontierOrdering), Map(node.state -> node))
    }

    def lowestCost(frontier: Frontier): Int = frontier.iterator.map(_._3.cost).min

    def terminated(solution: Option[Meeting], halfF: Half, halfB: Half): Boolean =
      halfF.frontier.isEmpty || halfB.frontier.isEmpty || solution.exists { meeting =>
        val bound = math.max(
          math.max(halfF.frontier.head._1, halfB.frontier.head._1),
          (lowestCost(halfF.frontier) + lowestCost(halfB.frontier)).toDouble
        )
        cost(meeting).toDouble <= bound
      }

    def proceed(
        forward: Boolean,
        current: Half,
        other: Half,
        solution: Option[Meeting],
        counter: Long
    ): (Half, Option[Meeting], Long) = {
      val node   = current.frontier.head._3
      val popped = current.copy(frontier = current.frontier.tail)
      current.problem.actions(node.state).foldLeft((popped, solution, counter)) {
        case ((h, sol, c), action) =>
          val child = newChildNode(h.problem, node, action)
          val s     = child.state
          if (h.reached.get(s).forall(reached => child.cost < reached.cost)) {
            val updated =
              h.copy(frontier = h.frontier + ((h.f(child), c, child)), reached = h.reached.updated(s, child))
            val solution2 = other.reached.get(s).map(node2 => if (forward) (child, node2) else (node2, child))
            (updated, best(sol, solution2), c + 1)
          } else (h, sol, c)
      }
    }

    @tailrec def loop(halfF: Half, halfB: Half, solution: Option[Meeting], counter: Long): Option[Meeting] =
      if (terminated(solution, halfF, halfB)) solution
      else if (halfF.frontier.head._1 < halfB.frontier.head._1) {
        val (updatedF, updatedSolution, updatedCounter) = proceed(true, halfF, halfB, solution, counter)
        loop(updatedF, halfB, updatedSolution, updatedCounter)
      } else {
        val (updatedB, updatedSolution, updatedCounter) = proceed(false, halfB, halfF, solution, counter)
        loop(halfF, updatedB, updatedSolution, updatedCounter)
      }

    val halfF = half(problemF, fF, 0L)
    val halfB = half(problemB, fB, 1L)
    val start = halfB.reached.get(problemF.initialState).map(nodeB => (halfF.frontier.head._3, nodeB))
    loop(halfF, halfB, start, 2L).map(meeting => joinNodes(problemF, meeting))
  }

  /** The forward actions to the state of the meeting, then those that retrace the backward path to the goal. */
  def joinNodes(problemF: Problem[State, Action], meeting: (Node, Node)): List[Action] = {
    @tailrec def retrace(node: Node, actions: List[Action]): List[Action] = node.parent match {
      case None => actions.reverse
      case Some(next) =>
        val action = problemF
          .actions(node.state)
          .filter(a => problemF.result(node.state, a) == next.state)
          .minBy(a => problemF.stepCost(node.state, a, next.state))
        retrace(next, action :: actions)
    }

    solution(meeting._1) ++ retrace(meeting._2, Nil)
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
