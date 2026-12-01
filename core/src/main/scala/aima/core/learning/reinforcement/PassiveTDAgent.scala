package aima.core.learning.reinforcement

import aima.core.agent.StatelessAgent

/**
  * <pre>
  * function PASSIVE-TD-AGENT(percept) returns an action
  *   inputs: percept, a percept indicating the current state s' and reward signal r'
  *   persistent: &pi;, a fixed policy
  *               U, a table of utilities, initially empty
  *               N<sub>s</sub>, a table of frequencies for states, initially zero
  *               s, a, r, the previous state, action, and reward, initially null
  *
  *   if s' is new then U[s'] &larr; r'
  *   if s is not null then
  *     increment N<sub>s</sub>[s]
  *     U[s] &larr; U[s] + &alpha;(N<sub>s</sub>[s])(r + &gamma; U[s'] - U[s])
  *   if s'.TERMINAL? then s, a, r &larr; null else s, a, r &larr; s', &pi;[s'], r'
  *   return a
  * </pre>
  *
  * Figure 21.4 (3rd edition; 22.4 in the 4th edition, as PASSIVE-TD-LEARNER).
  *
  * As for [[PassiveADPAgent]], the reward is that of the state, as in the 3rd edition (the 4th edition uses the
  * reward of the transition from s to s' and starts the utility of a new state at 0). The step size &alpha;(n)
  * defaults to 60 / (59 + n), which decreases as the state is visited more often, as convergence requires.
  *
  * @author Donato Meoli
  */
final class PassiveTDAgent[S, A](
    pi: Map[S, A],
    isTerminal: S => Boolean,
    gamma: Double,
    alpha: Int => Double = n => 60.0 / (59 + n)
) extends StatelessAgent[StateReward[S], Option[A], PassiveTDAgentState[S, A]] {

  override val agentFunction: AgentFunction = {
    case (StateReward(sPrime, rPrime), prior) =>
      val seen = if (prior.u.contains(sPrime)) prior else prior.copy(u = prior.u.updated(sPrime, rPrime))

      val updated = (seen.s, seen.r) match {
        case (Some(s), Some(r)) =>
          val n  = seen.ns.getOrElse(s, 0) + 1
          val us = seen.u.getOrElse(s, r)
          seen.copy(
            u = seen.u.updated(s, us + alpha(n) * (r + gamma * seen.u(sPrime) - us)),
            ns = seen.ns.updated(s, n)
          )
        case _ => seen
      }

      val action = if (isTerminal(sPrime)) None else pi.get(sPrime)
      (action, updated.copy(s = action.map(_ => sPrime), a = action, r = action.map(_ => rPrime)))
  }
}

/** The persistent state of [[PassiveTDAgent]]: the utilities U, the counts N<sub>s</sub>, and the previous state,
  * action and reward.
  */
final case class PassiveTDAgentState[S, A](
    u: Map[S, Double],
    ns: Map[S, Int],
    s: Option[S],
    a: Option[A],
    r: Option[Double]
)

object PassiveTDAgentState {
  def apply[S, A]: PassiveTDAgentState[S, A] = new PassiveTDAgentState[S, A](Map.empty, Map.empty, None, None, None)
}
