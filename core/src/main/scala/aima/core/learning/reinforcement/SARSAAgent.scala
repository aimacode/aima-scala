package aima.core.learning.reinforcement

import aima.core.agent.StatelessAgent

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/** The SARSA agent (State-Action-Reward-State-Action), the on-policy temporal-difference control agent of section
  * 21.3.2 (3rd edition; 22.3.3 in the 4th edition), after `SARSALearningAgent` of aima-python. It is the
  * [[QLearningAgent]] with the update rule (equation 21.9 of the 3rd edition; 22.7 in the 4th edition)
  *
  * Q(s, a) &larr; Q(s, a) + &alpha;(N<sub>sa</sub>[s, a])(r + &gamma; Q(s&prime;, a&prime;) &minus; Q(s, a)),
  *
  * where a&prime; is the action that the agent takes in s&prime;, chosen before the update by the same exploration
  * function f(u, n) = R+ if n &lt; N<sub>e</sub>, u otherwise, with the ties broken at random: SARSA learns the
  * value of the policy it follows, exploration included, rather than that of the greedy policy. As for the
  * Q-learning agent, the reward is that of the state, the only action of a terminal state is None, with
  * Q[s&prime;, None] its reward, and after a terminal state the agent returns None and forgets s, a and r.
  *
  * @author Donato Meoli
  */
final class SARSAAgent[S, A](
    actions: S => List[A],
    isTerminal: S => Boolean,
    gamma: Double,
    ne: Int,
    rPlus: Double,
    random: Random,
    alpha: Int => Double = n => 60.0 / (59 + n)
) extends StatelessAgent[StateReward[S], Option[A], QLearningAgentState[S, A]] {

  def f(u: Double, n: Int): Double = if (n < ne) rPlus else u

  /** The action of the exploration policy in the state (None in a terminal state). */
  private def choose(state: QLearningAgentState[S, A], s: S): Option[A] =
    if (isTerminal(s)) None
    else
      actions(s).map(b => (b, f(state.q.getOrElse((s, Some(b)), 0.0), state.nsa.getOrElse((s, Some(b)), 0)))) match {
        case Nil => None
        case explored =>
          val best = explored.map(_._2).max
          val tied = explored.collect { case (b, value) if value >= best - 1e-12 => b }
          Some(tied(random.nextInt(tied.size)))
      }

  override val agentFunction: AgentFunction = {
    case (StateReward(sPrime, rPrime), prior) =>
      val terminal =
        if (isTerminal(sPrime)) prior.copy(q = prior.q.updated((sPrime, Option.empty[A]), rPrime)) else prior
      val aPrime = choose(terminal, sPrime)

      val updated = (terminal.s, terminal.a, terminal.r) match {
        case (Some(s), Some(a), Some(r)) =>
          val n = terminal.nsa.getOrElse((s, Some(a)), 0) + 1
          val q = terminal.q.getOrElse((s, Some(a)), 0.0)
          val target = r + gamma * terminal.q.getOrElse((sPrime, aPrime), 0.0)
          terminal.copy(
            q = terminal.q.updated((s, Some(a)), q + alpha(n) * (target - q)),
            nsa = terminal.nsa.updated((s, Some(a)), n)
          )
        case _ => terminal
      }

      aPrime match {
        case None    => (None, updated.copy(s = None, a = None, r = None))
        case Some(a) => (Some(a), updated.copy(s = Some(sPrime), a = Some(a), r = Some(rPrime)))
      }
  }

  /** The action with the highest Q-value in the state (the first on ties), the greedy policy learned so far. */
  def greedyAction(state: QLearningAgentState[S, A], s: S): Option[A] = actions(s) match {
    case Nil   => None
    case moves => Some(moves.maxBy(b => state.q.getOrElse((s, Some(b)), 0.0)))
  }
}
