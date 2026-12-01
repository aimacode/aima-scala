package aima.core.multiagent

import scala.annotation.tailrec

/** The solution of a two-player zero-sum game: its value for the row player and the optimal mixed strategies of the
  * row (maximizing) and the column (minimizing) player.
  *
  * @author Donato Meoli
  */
final case class ZeroSumSolution(value: Double, rowStrategy: Vector[Double], columnStrategy: Vector[Double])

/** Non-cooperative game theory for two-player games in normal form (section 18.2 of the 4th edition), after
  * aima-python's game_theory.py.
  *
  * A game is given by the payoff matrices of the two players, payoff1(i)(j) and payoff2(i)(j) being the utilities of
  * the row and of the column player when the row player plays its strategy i and the column player its strategy j.
  * For a single player, a payoff matrix has the strategies of that player as rows and those of the opponents as
  * columns, so the column player of a game is analyzed with the transpose of its matrix.
  */
object StrategicGames {

  type Payoff = Vector[Vector[Double]]

  /** Whether the strategy s dominates the strategy t for the player with this payoff matrix: strongly if s is better
    * than t against every strategy of the opponents, weakly if s is never worse and better at least once.
    */
  def dominates(payoff: Payoff, s: Int, t: Int, strongly: Boolean = true): Boolean =
    dominatesOn(payoff(s).indices.toList, j => payoff(s)(j), j => payoff(t)(j), strongly)

  /** The strategy that dominates all the other strategies of the player, if any. */
  def dominantStrategy(payoff: Payoff, strongly: Boolean = true): Option[Int] =
    payoff.indices.find(s => payoff.indices.forall(t => t == s || dominates(payoff, s, t, strongly)))

  /** The iterated elimination of dominated strategies: in each round, a strategy of the row player dominated by
    * another of its strategies against the surviving columns is removed, then one of the column player against the
    * surviving rows, until none is. The result is the surviving strategies of the two players, as indices of the
    * original game.
    */
  def iteratedDominance(payoff1: Payoff, payoff2: Payoff, strongly: Boolean = true): (List[Int], List[Int]) = {
    // a strategy of own dominated by another one of own against the strategies of opponent
    def findDominated(own: List[Int], opponent: List[Int], u: (Int, Int) => Double): Option[Int] =
      own.find(s => own.exists(t => t != s && dominatesOn(opponent, o => u(t, o), o => u(s, o), strongly)))

    @tailrec def loop(rows: List[Int], columns: List[Int]): (List[Int], List[Int]) = {
      val row         = findDominated(rows, columns, (i, j) => payoff1(i)(j))
      val keptRows    = rows.filterNot(r => row.contains(r))
      val column      = findDominated(columns, keptRows, (j, i) => payoff2(i)(j))
      val keptColumns = columns.filterNot(c => column.contains(c))
      if (row.isEmpty && column.isEmpty) (keptRows, keptColumns) else loop(keptRows, keptColumns)
    }

    loop(payoff1.indices.toList, payoff1.head.indices.toList)
  }

  /** The pure-strategy Nash equilibria (i, j), where each player plays a best response to the strategy of the other,
    * by rows and then by columns.
    */
  def pureNashEquilibria(payoff1: Payoff, payoff2: Payoff): List[(Int, Int)] =
    for {
      i <- payoff1.indices.toList
      j <- payoff1(i).indices.toList
      if payoff1.indices.forall(k => payoff1(i)(j) >= payoff1(k)(j))
      if payoff2(i).indices.forall(k => payoff2(i)(j) >= payoff2(i)(k))
    } yield (i, j)

  /** The solution of the zero-sum game in which the row player receives payoff and the column player its negation,
    * by linear programming. The payoffs are shifted by a constant to make them positive, so that the value is
    * positive too; then the column player's program is max &sum;<sub>j</sub> w<sub>j</sub> subject to
    * &sum;<sub>j</sub> payoff(i)(j) w<sub>j</sub> &le; 1, w &ge; 0, the value is 1 / &sum;<sub>j</sub>
    * w<sub>j</sub> less the shift, the column strategy is w normalized, and the row strategy is the normalized
    * solution of the dual program, which is the row player's one (von Neumann's minimax theorem).
    */
  def solveZeroSumGame(payoff: Payoff): ZeroSumSolution = {
    val shift   = 1.0 - payoff.flatten.reduce((p, q) => math.min(p, q))
    val shifted = payoff.map(_.map(_ + shift))
    val lp      = LinearProgram.maximize(Vector.fill(payoff.head.size)(1.0), shifted, Vector.fill(payoff.size)(1.0))
    ZeroSumSolution(1.0 / lp.value - shift, lp.dual.map(_ / lp.dual.sum), lp.x.map(_ / lp.x.sum))
  }

  private def dominatesOn(opponent: List[Int], s: Int => Double, t: Int => Double, strongly: Boolean): Boolean =
    if (strongly) opponent.forall(o => s(o) > t(o))
    else opponent.forall(o => s(o) >= t(o)) && opponent.exists(o => s(o) > t(o))
}
