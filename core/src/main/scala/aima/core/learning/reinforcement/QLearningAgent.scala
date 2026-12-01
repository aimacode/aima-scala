package aima.core.learning.reinforcement

import aima.core.agent.StatelessAgent

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
  * <pre>
  * function Q-LEARNING-AGENT(percept) returns an action
  *   inputs: percept, a percept indicating the current state s' and reward signal r'
  *   persistent: Q, a table of action values indexed by state and action, initially zero
  *               N<sub>sa</sub>, a table of frequencies for state-action pairs, initially zero
  *               s, a, r, the previous state, action, and reward, initially null
  *
  *   if TERMINAL?(s') then Q[s', None] &larr; r'
  *   if s is not null then
  *     increment N<sub>sa</sub>[s, a]
  *     Q[s, a] &larr; Q[s, a] + &alpha;(N<sub>sa</sub>[s, a])(r + &gamma; max<sub>a'</sub> Q[s', a'] - Q[s, a])
  *   s, a, r &larr; s', argmax<sub>a'</sub> f(Q[s', a'], N<sub>sa</sub>[s', a']), r'
  *   return a
  * </pre>
  *
  * Figure 21.8 (3rd edition; 22.8 in the 4th edition).
  *
  * The 3rd edition writes TERMINAL?(s) and Q[s, None] in the first line; the terminal state meant is the current
  * one, s', whose only action is None, so that max<sub>a'</sub> Q[s', a'] is its reward. After a terminal state the
  * agent returns None and forgets s, a and r, so that the next trial starts afresh. As for [[PassiveADPAgent]], the
  * reward is that of the state, as in the 3rd edition (the 4th edition rewards the transitions and drops r from
  * the persistent variables).
  *
  * The exploration function is that of section 21.3.1 (22.3.1 in the 4th edition): f(u, n) = R+ if n &lt; N<sub>e</sub>,
  * u otherwise. The ties of the argmax, frequent while every action still has the optimistic value R+, are broken
  * at random: always trying the actions in the same order would explore the first ones only in the early trials,
  * when their Q-values still reflect the initial zeros, and the agent could stay with a worse action.
  *
  * @author Donato Meoli
  */
final class QLearningAgent[S, A](
    actions: S => List[A],
    isTerminal: S => Boolean,
    gamma: Double,
    ne: Int,
    rPlus: Double,
    random: Random,
    alpha: Int => Double = n => 60.0 / (59 + n)
) extends StatelessAgent[StateReward[S], Option[A], QLearningAgentState[S, A]] {

  def f(u: Double, n: Int): Double = if (n < ne) rPlus else u

  private def actionsIn(s: S): List[Option[A]] = if (isTerminal(s)) List(None) else actions(s).map(Some(_))

  override val agentFunction: AgentFunction = {
    case (StateReward(sPrime, rPrime), prior) =>
      val terminal = if (isTerminal(sPrime)) prior.copy(q = prior.q.updated((sPrime, Option.empty[A]), rPrime)) else prior

      val updated = (terminal.s, terminal.a, terminal.r) match {
        case (Some(s), Some(a), Some(r)) =>
          val n      = terminal.nsa.getOrElse((s, Some(a)), 0) + 1
          val q      = terminal.q.getOrElse((s, Some(a)), 0.0)
          val maxQ   = actionsIn(sPrime).map(b => terminal.q.getOrElse((sPrime, b), 0.0)).max
          val target = r + gamma * maxQ
          terminal.copy(
            q = terminal.q.updated((s, Some(a)), q + alpha(n) * (target - q)),
            nsa = terminal.nsa.updated((s, Some(a)), n)
          )
        case _ => terminal
      }

      if (isTerminal(sPrime)) (None, updated.copy(s = None, a = None, r = None))
      else {
        val explored = actions(sPrime).map { b =>
          (b, f(updated.q.getOrElse((sPrime, Some(b)), 0.0), updated.nsa.getOrElse((sPrime, Some(b)), 0)))
        }
        explored match {
          case Nil => (None, updated.copy(s = None, a = None, r = None))
          case _ =>
            val best = explored.map(_._2).max
            val tied = explored.collect { case (b, value) if value >= best - 1e-12 => b }
            val a    = tied(random.nextInt(tied.size))
            (Some(a), updated.copy(s = Some(sPrime), a = Some(a), r = Some(rPrime)))
        }
      }
  }

  /** The action with the highest Q-value in the state (the first on ties), the greedy policy learned so far. */
  def greedyAction(state: QLearningAgentState[S, A], s: S): Option[A] = actions(s) match {
    case Nil   => None
    case moves => Some(moves.maxBy(b => state.q.getOrElse((s, Some(b)), 0.0)))
  }
}

/** The persistent state of [[QLearningAgent]]: the Q-values and the counts N<sub>sa</sub>, indexed by the state and
  * the action (None in a terminal state), and the previous state, action and reward.
  */
final case class QLearningAgentState[S, A](
    q: Map[(S, Option[A]), Double],
    nsa: Map[(S, Option[A]), Int],
    s: Option[S],
    a: Option[A],
    r: Option[Double]
)

object QLearningAgentState {
  def apply[S, A]: QLearningAgentState[S, A] = new QLearningAgentState[S, A](Map.empty, Map.empty, None, None, None)
}
