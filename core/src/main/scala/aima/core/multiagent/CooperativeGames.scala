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

  /** A payoff in the core of the game, as the share of each player, or None if the core is empty.
    *
    * The core is the set of the x with x(C) &ge; v(C) for every nonempty coalition C and x(N) = v(N), so it is
    * nonempty if and only if the minimum of x(N) subject to x(C) &ge; v(C) for every C, the grand coalition included,
    * is v(N), and then every optimal x is in the core. Writing x<sub>i</sub> = v({i}) + z<sub>i</sub>, where z
    * &ge; 0 since the singletons are coalitions, this is the program min &sum;<sub>i</sub> z<sub>i</sub> subject to
    * z(C) &ge; v(C) &minus; &sum;<sub>i &isin; C</sub> v({i}), z &ge; 0, which is the dual of max &sum;<sub>C</sub>
    * (v(C) &minus; &sum;<sub>i &isin; C</sub> v({i})) y<sub>C</sub> subject to &sum;<sub>C &ni; i</sub>
    * y<sub>C</sub> &le; 1 for every player i, y &ge; 0: a program that [[LinearProgram]] solves from the origin,
    * whose dual solution is z.
    */
  def corePoint[P](players: List[P], v: Set[P] => Double): Option[Map[P, Double]] = {
    val coalitions = (1 to players.size).toList.flatMap(size => players.combinations(size).toList)
    val single     = players.map(i => (i, v(Set(i)))).toMap
    val excess     = coalitions.toVector.map(c => v(c.toSet) - c.map(single).sum)
    val membership = players.toVector.map(i => coalitions.toVector.map(c => if (c.contains(i)) 1.0 else 0.0))
    val lp         = LinearProgram.maximize(excess, membership, Vector.fill(players.size)(1.0))
    val minimum    = single.values.sum + lp.value
    val grand      = v(players.toSet)
    if (minimum > grand + 1e-9 * math.max(1.0, math.abs(minimum))) None
    else Some(players.zip(lp.dual).map { case (i, z) => (i, single(i) + z) }.toMap)
  }

  /** Whether the core of the game is empty, i.e., whether every division of v(N) leaves some coalition that would be
    * better off on its own.
    */
  def isCoreEmpty[P](players: List[P], v: Set[P] => Double): Boolean = corePoint(players, v).isEmpty
}
