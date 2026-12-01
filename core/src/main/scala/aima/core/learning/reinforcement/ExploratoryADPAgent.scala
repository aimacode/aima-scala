package aima.core.learning.reinforcement

import aima.core.agent.StatelessAgent

import scala.math.Ordering.Double.TotalOrdering

/** An active ADP agent with an exploration function (section 21.3.1 of the 3rd edition; 22.3.1 in the 4th edition):
  * it learns the model P(s&prime; | s, a) from the outcome counts as [[PassiveADPAgent]], but instead of following a
  * fixed policy it estimates the optimistic utilities of equation 21.5 (22.5 in the 4th edition),
  *
  * U<sup>+</sup>(s) &larr; R(s) + &gamma; max<sub>a</sub> f(&sum;<sub>s&prime;</sub> P(s&prime; | s, a)
  * U<sup>+</sup>(s&prime;), N(s, a)),
  *
  * with the exploration function f(u, n) = R<sup>+</sup> if n &lt; N<sub>e</sub> and u otherwise, and in each state
  * it takes the action that maximizes the same expression (the first one of A(s) on ties). An action tried fewer
  * than N<sub>e</sub> times thus looks as good as the best possible reward R<sup>+</sup>, which draws the agent to
  * try each action in each state at least N<sub>e</sub> times before it settles on the greedy one.
  *
  * As in [[PassiveADPAgent]], the reward is that of the state, and the update of U<sup>+</sup> is k sweeps of the
  * equation over the states seen so far, starting from the current utilities.
  *
  * @author Donato Meoli
  */
final class ExploratoryADPAgent[S, A](
    actions: S => List[A],
    isTerminal: S => Boolean,
    gamma: Double,
    ne: Int,
    rPlus: Double,
    k: Int = 20
) extends StatelessAgent[StateReward[S], Option[A], ExploratoryADPAgentState[S, A]] {

  def f(u: Double, n: Int): Double = if (n < ne) rPlus else u

  /** &sum;<sub>s&prime;</sub> P(s&prime; | s, a) U(s&prime;) with the model learned so far (0 before any outcome). */
  def expectedUtility(u: Map[S, Double], state: ExploratoryADPAgentState[S, A], s: S, a: A): Double =
    (for {
      n        <- state.nsa.get((s, a))
      outcomes <- state.nsPrimeGivenSa.get((s, a))
    } yield outcomes.map { case (t, count) => count.toDouble / n * u.getOrElse(t, 0.0) }.sum).getOrElse(0.0)

  private def optimistic(u: Map[S, Double], state: ExploratoryADPAgentState[S, A], s: S, a: A): Double =
    f(expectedUtility(u, state, s, a), state.nsa.getOrElse((s, a), 0))

  def update(u: Map[S, Double], state: ExploratoryADPAgentState[S, A]): Map[S, Double] = {
    def sweep(current: Map[S, Double]): Map[S, Double] = current.map {
      case (s, _) =>
        val moves = if (isTerminal(s)) Nil else actions(s)
        val best  = moves.map(optimistic(current, state, s, _)).maxOption
        s -> (state.r(s) + best.fold(0.0)(gamma * _))
    }

    (1 to k).foldLeft(u)((current, _) => sweep(current))
  }

  override val agentFunction: AgentFunction = {
    case (StateReward(sPrime, rPrime), prior) =>
      val seen =
        if (prior.u.contains(sPrime)) prior
        else prior.copy(u = prior.u.updated(sPrime, rPrime), r = prior.r.updated(sPrime, rPrime))

      val counted = (seen.s, seen.a) match {
        case (Some(s), Some(a)) =>
          val outcomes = seen.nsPrimeGivenSa.getOrElse((s, a), Map.empty[S, Int])
          seen.copy(
            nsa = seen.nsa.updated((s, a), seen.nsa.getOrElse((s, a), 0) + 1),
            nsPrimeGivenSa = seen.nsPrimeGivenSa.updated((s, a), outcomes.updated(sPrime, outcomes.getOrElse(sPrime, 0) + 1))
          )
        case _ => seen
      }

      val updated = counted.copy(u = update(counted.u, counted))
      val action =
        if (isTerminal(sPrime)) None
        else
          actions(sPrime) match {
            case Nil => None
            case moves =>
              val best = moves.map(optimistic(updated.u, updated, sPrime, _)).max
              moves.find(a => optimistic(updated.u, updated, sPrime, a) >= best - 1e-12)
          }
      (action, updated.copy(s = action.map(_ => sPrime), a = action))
  }

  /** The action with the highest expected utility in the state under the model learned so far (the first on ties),
    * the greedy policy once the exploration is over.
    */
  def greedyAction(state: ExploratoryADPAgentState[S, A], s: S): Option[A] = actions(s) match {
    case Nil   => None
    case moves => Some(moves.maxBy(expectedUtility(state.u, state, s, _)))
  }
}

/** The persistent state of [[ExploratoryADPAgent]]: the optimistic utilities U<sup>+</sup>, the rewards R of the
  * states seen, the counts N<sub>sa</sub> and N<sub>s'|sa</sub> (indexed by the pair (s, a) and then by s'), and the
  * previous state and action.
  */
final case class ExploratoryADPAgentState[S, A](
    u: Map[S, Double],
    r: Map[S, Double],
    nsa: Map[(S, A), Int],
    nsPrimeGivenSa: Map[(S, A), Map[S, Int]],
    s: Option[S],
    a: Option[A]
)

object ExploratoryADPAgentState {
  def apply[S, A]: ExploratoryADPAgentState[S, A] =
    new ExploratoryADPAgentState[S, A](Map.empty, Map.empty, Map.empty, Map.empty, None, None)
}
