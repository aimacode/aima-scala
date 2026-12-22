package aima.core.search.adversarial

import scala.math.Ordering.Double.TotalOrdering

import scala.annotation.tailrec
import scala.util.Random

/** A node of the Monte Carlo search tree: the number of playouts through it, the sum of their utilities (for the
  * player to move at the root), and its children, with the actions that lead to them (empty until it is expanded).
  *
  * @author Donato Meoli
  */
final case class MCTSNode[STATE, ACTION](
    state: STATE,
    playouts: Int,
    utility: Double,
    children: List[(ACTION, MCTSNode[STATE, ACTION])]
)

/**
  * <pre>
  * function MONTE-CARLO-TREE-SEARCH(state) returns an action
  *   tree &larr; NODE(state)
  *   while IS-TIME-REMAINING() do
  *     leaf &larr; SELECT(tree)
  *     child &larr; EXPAND(leaf)
  *     result &larr; SIMULATE(child)
  *     BACK-PROPAGATE(result, child)
  *   return the move in ACTIONS(state) whose node has highest number of playouts
  * </pre>
  *
  * Figure 5.11 in the 4th edition (not in the 3rd edition).
  *
  * The time is a number of iterations. SELECT follows the children with the highest upper confidence bound
  * (UCB1, with exploration constant c), each player maximizing its own average utility; EXPAND adds all the
  * successors of the leaf and returns the first one; SIMULATE plays random moves until the game ends. As in
  * [[MinimaxDecision]], the utility is that of the player to move in the state given to the search, and the other
  * player has the opposite utility. Without iterations no move has a playout, and the first move of ACTIONS(state)
  * is returned, as on any other tie; noAction when the state is terminal or has no moves.
  */
object MonteCarloTreeSearch {

  def monteCarloTreeSearch[PLAYER, STATE, ACTION](
      g: Game[PLAYER, STATE, ACTION],
      noAction: ACTION,
      iterations: Int,
      random: Random,
      c: Double = math.sqrt(2.0)
  ): (STATE) => ACTION = { (state: STATE) =>
    type Node = MCTSNode[STATE, ACTION]

    val player = g.getPlayer(state)

    def ucb(parent: Node, child: Node): Double =
      if (child.playouts == 0) Double.PositiveInfinity
      else {
        val average      = child.utility / child.playouts
        val exploitation = if (g.getPlayer(parent.state) == player) average else -average
        exploitation + c * math.sqrt(math.log(parent.playouts.toDouble) / child.playouts)
      }

    @tailrec def simulate(s: STATE): Double =
      if (g.isTerminalState(s)) g.utility(s, player).value
      else
        g.getActions(s) match {
          case Nil     => g.utility(s, player).value
          case actions => simulate(g.result(s, actions(random.nextInt(actions.size))))
        }

    def backPropagate(node: Node, result: Double): Node =
      node.copy(playouts = node.playouts + 1, utility = node.utility + result)

    // one SELECT / EXPAND / SIMULATE / BACK-PROPAGATE cycle on the subtree of node: the updated subtree and the result
    def iterate(node: Node): (Node, Double) =
      if (g.isTerminalState(node.state)) {
        val result = g.utility(node.state, player).value
        (backPropagate(node, result), result)
      } else
        node.children match {
          case Nil =>
            val successors = g.getActions(node.state).map { a =>
              (a, MCTSNode[STATE, ACTION](g.result(node.state, a), 0, 0.0, Nil))
            }
            successors match {
              case Nil =>
                val result = simulate(node.state)
                (backPropagate(node, result), result)
              case (a, child) :: rest =>
                val result = simulate(child.state)
                (backPropagate(node, result).copy(children = (a, backPropagate(child, result)) :: rest), result)
            }
          case children =>
            val i                      = children.indices.maxBy(j => ucb(node, children(j)._2))
            val (a, child)             = children(i)
            val (updatedChild, result) = iterate(child)
            (backPropagate(node, result).copy(children = children.updated(i, (a, updatedChild))), result)
        }

    @tailrec def loop(tree: Node, i: Int): Node =
      if (i >= iterations) tree else loop(iterate(tree)._1, i + 1)

    loop(MCTSNode[STATE, ACTION](state, 0, 0.0, Nil), 0).children match {
      case Nil if g.isTerminalState(state) => noAction
      case Nil                             => g.getActions(state).headOption.getOrElse(noAction)
      case children                        => children.maxBy(_._2.playouts)._1
    }
  }
}
