package aima.core.mdp

import scala.annotation.tailrec
import scala.math.Ordering.Double.TotalOrdering

/**
  * <pre>
  * function VALUE-ITERATION(mdp, &epsilon;) returns a utility function
  *   inputs: mdp, an MDP with states S, actions A(s), transition model P(s&prime; | s, a),
  *             rewards R(s, a, s&prime;), discount &gamma;
  *           &epsilon;, the maximum error allowed in the utility of any state
  *   local variables: U, U&prime;, vectors of utilities for states in S, initially zero
  *                    &delta;, the maximum relative change in the utility of any state
  *
  *   repeat
  *     U &larr; U&prime;; &delta; &larr; 0
  *     for each state s in S do
  *       U&prime;[s] &larr; max<sub>a &isin; A(s)</sub> Q-VALUE(mdp, s, a, U)
  *       if |U&prime;[s] &minus; U[s]| &gt; &delta; then &delta; &larr; |U&prime;[s] &minus; U[s]|
  *   until &delta; &le; &epsilon;(1 &minus; &gamma;)/&gamma;
  *   return U
  * </pre>
  *
  * Figure 17.4 (3rd edition; 17.6 in the 4th edition).
  *
  * The utility of a terminal state, which has no actions, is 0. The result is the last U&prime;, the one for which
  * the bound on the error holds. With &gamma; = 1 the bound &epsilon;(1 &minus; &gamma;)/&gamma; is 0 and the loop
  * may never end, so the iteration stops when &delta; &le; &epsilon; instead.
  *
  * @author Donato Meoli
  */
object ValueIteration {

  def apply[S, A](mdp: MDP[S, A], epsilon: Double): Map[S, Double] = {
    MDP.requireDiscount(mdp)
    val threshold = if (mdp.gamma < 1.0) epsilon * (1.0 - mdp.gamma) / mdp.gamma else epsilon

    @tailrec def loop(u: Map[S, Double]): Map[S, Double] = {
      val uPrime = mdp.states.map { s =>
        mdp.actions(s).map(MDP.qValue(mdp, s, _, u)) match {
          case Nil     => (s, 0.0)
          case qValues => (s, qValues.max)
        }
      }.toMap
      val delta = mdp.states.map(s => math.abs(uPrime(s) - u(s))).max
      if (delta <= threshold) uPrime else loop(uPrime)
    }

    loop(mdp.states.map(s => (s, 0.0)).toMap)
  }

  /** The first k steps of value iteration, as the list V<sub>0</sub>, ..., V<sub>k</sub> of the utility estimates:
    * V<sub>0</sub> is u0 (0 in every state by default) and V<sub>i+1</sub>(s) = max<sub>a &isin; A(s)</sub>
    * &sum;<sub>s&prime;</sub> P(s&prime; | s, a) [R(s, a, s&prime;) + &gamma; V<sub>i</sub>(s&prime;)], the Bellman
    * update of the loop above, with V<sub>i+1</sub>(s) = 0 in a terminal state. The last estimate tends to the
    * result of [[ValueIteration.apply]] as k grows.
    */
  def sequence[S, A](mdp: MDP[S, A], k: Int, u0: Option[Map[S, Double]] = None): List[Map[S, Double]] = {
    MDP.requireDiscount(mdp)
    require(k >= 0, s"the number of steps must be nonnegative, not $k")
    val start = u0.getOrElse(mdp.states.map(s => (s, 0.0)).toMap)
    List.iterate(start, k + 1) { u =>
      mdp.states.map { s =>
        mdp.actions(s).map(MDP.qValue(mdp, s, _, u)) match {
          case Nil     => (s, 0.0)
          case qValues => (s, qValues.max)
        }
      }.toMap
    }
  }
}
