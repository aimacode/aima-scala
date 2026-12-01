package aima.core.search.informed

import aima.core.search.{HeuristicsNode, Problem, ProblemSearch}
import scala.math.Ordering.Double.TotalOrdering

import scala.annotation.tailrec

/** A node of the SMA* tree: the search node, the depth, the backed-up f-value, the actions not tried yet, the
  * backed-up f-values of the successors dropped from memory, and the identifiers of the successors in memory.
  * The identifiers grow with the time of creation, so they also tell the newest node from the oldest.
  *
  * @author Donato Meoli
  */
final case class SMAStarEntry[State, Action](
    node: HeuristicsNode[State, Action],
    id: Long,
    parent: Option[Long],
    depth: Int,
    f: Double,
    pending: List[Action],
    forgotten: Map[Action, Double],
    children: List[Long]
)

/**
  * <pre>
  * function SMA*(problem, memory) returns a solution node or failure
  *   root &larr; NODE(problem.INITIAL)
  *   tree &larr; a tree holding root as its only node
  *   while true do
  *     n &larr; the newest node of tree with the lowest PRIORITY, among the goal nodes and the nodes with a successor not in tree
  *     if there is no such n or PRIORITY(n) = &infin; then return failure
  *     if problem.IS-GOAL(n.STATE) then return n
  *     if tree holds memory nodes then
  *       worst &larr; the oldest leaf of tree other than root and n with the highest f
  *       if there is no such worst then // tree is one path that fills the memory
  *         n.f &larr; &infin;; mark every successor of n as generated; BACKUP(n.PARENT)
  *         continue
  *       remove worst from tree
  *       worst.PARENT.FORGOTTEN[worst.ACTION] &larr; worst.f
  *       BACKUP(worst.PARENT)
  *     s &larr; NEXT-SUCCESSOR(n) // a new one, else the forgotten one with the lowest f
  *     if problem.IS-GOAL(s.STATE) then s.f &larr; max(n.f, g(s) + h(s))
  *     else if DEPTH(s) &ge; memory - 1 or s has no successors then s.f &larr; &infin;
  *     else s.f &larr; max(n.f, g(s) + h(s), the f remembered for s, if any)
  *     add s to tree as a child of n
  *     BACKUP(n)
  *
  * function PRIORITY(n) returns the f of the next successor n would generate
  *   if n is a goal or n has successors never generated then return n.f
  *   return the lowest value in n.FORGOTTEN
  *
  * function BACKUP(n)
  *   while n is not null and every successor of n has been generated do
  *     f &larr; the lowest f among the children of n in tree and the values in n.FORGOTTEN
  *     if f = n.f then return
  *     n.f &larr; f
  *     n &larr; n.PARENT
  * </pre>
  *
  * Section 3.5.5 in the 4th edition (section 3.5.3 in the 3rd edition), which describes SMA* in words.
  *
  * The search returns the best solution reachable within the memory, that is, with at most memory nodes on its path.
  */
trait SMAStarSearch[State, Action] extends ProblemSearch[State, Action, HeuristicsNode[State, Action]] {

  type Node      = HeuristicsNode[State, Action]
  type Heuristic = Node => Double

  private type Entry = SMAStarEntry[State, Action]
  private type Tree  = Map[Long, Entry]

  def search(problem: Problem[State, Action], noAction: Action, h: Heuristic, memory: Int): Option[List[Action]] = {
    def make(node: Node, id: Long, parent: Option[Long], depth: Int, parentF: Double, remembered: Option[Double]) = {
      val hValue  = h(node)
      val pending = problem.actions(node.state)
      val f =
        if (problem.isGoalState(node.state)) math.max(parentF, node.gValue + hValue)
        else if (depth >= memory - 1 || pending.isEmpty) Double.PositiveInfinity
        else math.max(math.max(parentF, node.gValue + hValue), remembered.getOrElse(0.0))
      SMAStarEntry(node.copy(hValue = Some(hValue)), id, parent, depth, f, pending, Map.empty[Action, Double], Nil)
    }

    def isGoal(n: Entry): Boolean   = problem.isGoalState(n.node.state)
    def complete(n: Entry): Boolean = n.pending.isEmpty && n.forgotten.isEmpty
    def priority(n: Entry): Double  = if (n.pending.nonEmpty || isGoal(n)) n.f else n.forgotten.values.min

    @tailrec def backup(tree: Tree, id: Option[Long]): Tree = id.map(tree) match {
      case Some(n) if n.pending.isEmpty =>
        val f = (n.children.map(tree(_).f) ++ n.forgotten.values).minOption.getOrElse(Double.PositiveInfinity)
        if (f == n.f) tree else backup(tree.updated(n.id, n.copy(f = f)), n.parent)
      case _ => tree
    }

    def drop(tree: Tree, worst: Entry): Tree = worst.parent.map(tree) match {
      case Some(parent) =>
        val updatedParent = parent.copy(
          children = parent.children.filterNot(_ == worst.id),
          forgotten = parent.forgotten.updated(worst.node.action, worst.f)
        )
        backup((tree - worst.id).updated(parent.id, updatedParent), Some(parent.id))
      case None => tree
    }

    def expand(tree: Tree, id: Long, newId: Long): Tree = {
      val n = tree(id)
      val (action, remembered, updatedN) = n.pending match {
        case a :: rest => (a, Option.empty[Double], n.copy(pending = rest))
        case Nil =>
          val (a, f) = n.forgotten.minBy(_._2)
          (a, Option(f), n.copy(forgotten = n.forgotten - a))
      }
      val s = make(newChildNode(problem, n.node, action), newId, Some(id), n.depth + 1, n.f, remembered)
      backup(tree.updated(id, updatedN.copy(children = updatedN.children :+ newId)).updated(newId, s), Some(id))
    }

    @tailrec def loop(tree: Tree, newId: Long): Option[List[Action]] = {
      val leaves = tree.values.filter(n => !complete(n) || isGoal(n))
      if (leaves.isEmpty) None
      else {
        val n = leaves.minBy(m => (priority(m), -m.id))
        if (priority(n) == Double.PositiveInfinity) None
        else if (isGoal(n)) Some(solution(n.node))
        else if (tree.size < memory) loop(expand(tree, n.id, newId), newId + 1)
        else {
          val droppable = tree.values.filter(m => m.children.isEmpty && m.id != 0L && m.id != n.id)
          if (droppable.isEmpty) { // the tree is one path that fills the memory
            val updatedN = n.copy(f = Double.PositiveInfinity, pending = Nil, forgotten = Map.empty[Action, Double])
            loop(backup(tree.updated(n.id, updatedN), n.parent), newId)
          } else {
            val worst = droppable.maxBy(m => (m.f, -m.id)) // the oldest among the worst
            loop(expand(drop(tree, worst), n.id, newId), newId + 1)
          }
        }
      }
    }

    val root = HeuristicsNode(problem.initialState, 0.0, None, None, noAction, None)
    loop(Map(0L -> make(root, 0L, None, 0, 0.0, None)), 1L)
  }

  def newChildNode(problem: Problem[State, Action], parent: Node, action: Action): Node = {
    val childState = problem.result(parent.state, action)
    val stepCost   = problem.stepCost(parent.state, action, childState)
    HeuristicsNode(childState, parent.gValue + stepCost, None, None, action, Some(parent))
  }
}
