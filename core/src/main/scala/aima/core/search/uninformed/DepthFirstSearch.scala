package aima.core.search.uninformed

import aima.core.search._

/**
  * Depth-first search: TREE-SEARCH and GRAPH-SEARCH of figure 3.7 (3rd edition) with a LIFO frontier, so that the
  * deepest node is expanded first (section 3.4.3 of the 3rd edition; 3.4.3 in the 4th edition, which gives no
  * pseudocode for it). The children of a node are pushed in the order of the actions, so the last action is tried
  * first, as in aima-python's depth_first_tree_search and depth_first_graph_search.
  *
  * The tree search does not terminate on a state space with loops; the graph search does not add the states already
  * explored or on the frontier.
  *
  * @author Donato Meoli
  */
trait DepthFirstTreeSearch[State, Action] extends TreeSearch[State, Action] {
  def newFrontier(state: State, noAction: Action) =
    new LIFOStackFrontier[State, Action, Node](StateNode(state, noAction, None))

  def newChildNode(problem: Problem[State, Action], parent: Node, action: Action): Node =
    StateNode(problem.result(parent.state, action), action, Some(parent))
}

/** The graph-search version of depth-first search: see [[DepthFirstTreeSearch]].
  *
  * @author Donato Meoli
  */
trait DepthFirstGraphSearch[State, Action] extends GraphSearch[State, Action] {
  def newFrontier(state: State, noAction: Action) =
    new LIFOStackFrontier[State, Action, Node](StateNode(state, noAction, None))
}
