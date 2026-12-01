package aima.core.multiagent

/** Cooperative game theory (section 18.3 of the 4th edition), after aima-python's game_theory.py.
  *
  * A cooperative game is given by its players N and its characteristic function v, which maps each coalition (a set
  * of players) to the value that its members can obtain together; v of the empty coalition is 0.
  *
  * @author Donato Meoli
  */
object CooperativeGames {

  /** The Shapley value of each player: the average, over the n! orderings of the players, of its marginal
    * contribution mc<sub>i</sub>(C) = v(C &cup; {i}) &minus; v(C) to the coalition C of the players before it.
    */
  def shapleyValue[P](players: List[P], v: Set[P] => Double): Map[P, Double] = {
    val orderings = players.permutations.toList
    val totals = orderings.foldLeft(players.map(i => (i, 0.0)).toMap) { (phi, order) =>
      order
        .foldLeft((phi, Set.empty[P])) {
          case ((acc, preceding), i) =>
            (acc.updated(i, acc(i) + v(preceding + i) - v(preceding)), preceding + i)
        }
        ._1
    }
    totals.map { case (i, total) => (i, total / orderings.size.toDouble) }
  }

  /** Whether the payoff (the share of each player) is in the core of the game: it distributes exactly v(N), and every
    * coalition C gets at least v(C), so that no coalition is better off on its own.
    */
  def isInCore[P](players: List[P], v: Set[P] => Double, payoff: Map[P, Double]): Boolean = {
    def share(coalition: List[P]): Double = coalition.map(payoff).sum
    val grand                             = v(players.toSet)
    val efficient                         = math.abs(share(players) - grand) <= 1e-8 + 1e-5 * math.abs(grand)
    efficient && (1 until players.size).forall { size =>
      players.combinations(size).forall(coalition => share(coalition) >= v(coalition.toSet) - 1e-9)
    }
  }
}
