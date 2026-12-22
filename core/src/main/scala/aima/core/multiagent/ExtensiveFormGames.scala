package aima.core.multiagent

/** A finite game in extensive form with perfect information (section 18.2.4 of the 4th edition): a leaf gives the
  * payoff of each player, the players being numbered from 0, and at a decision node the player chooses one of the
  * actions, each leading to a subtree.
  *
  * @author Donato Meoli
  */
sealed trait GameTree[+A]

final case class Leaf(payoffs: Vector[Double]) extends GameTree[Nothing]

final case class Decision[A](player: Int, moves: List[(A, GameTree[A])]) extends GameTree[A] {
  require(moves.nonEmpty, "a decision node needs at least one action")
}

/** Backward induction on a finite extensive-form game of perfect information (section 18.2.4 of the 4th edition),
  * after aima-python's game_theory.py.
  *
  * At each decision node, from the leaves up, the player picks the action whose subtree gives it the largest payoff
  * (the first such action, on ties), so the choices make up a subgame-perfect equilibrium. The result is the payoffs
  * of the equilibrium and the strategy, from the history of each decision node (the list of the actions that lead to
  * it from the root) to the action chosen there; the equilibrium path is the sequence of the actions chosen from the
  * root on.
  */
object BackwardInduction {

  def apply[A](tree: GameTree[A]): (Vector[Double], Map[List[A], A]) = solve(tree, Nil)

  private def solve[A](tree: GameTree[A], history: List[A]): (Vector[Double], Map[List[A], A]) = tree match {
    case Leaf(payoffs) => (payoffs, Map.empty)
    case Decision(player, moves) =>
      val choices: List[(A, GameTree[A])] = moves
      val solved = choices.map { case (action, subtree) => (action, solve(subtree, action :: history)) }
      val (best, (payoffs, _)) = solved.reduceLeft { (chosen, next) =>
        if (next._2._1(player) > chosen._2._1(player)) next else chosen
      }
      (payoffs, solved.map(_._2._2).foldLeft(Map(history.reverse -> best))(_ ++ _))
  }
}
