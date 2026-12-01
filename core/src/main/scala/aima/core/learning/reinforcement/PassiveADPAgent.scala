package aima.core.learning.reinforcement

import aima.core.agent.StatelessAgent

/**
  * <pre>
  * function PASSIVE-ADP-AGENT(percept) returns an action
  *   inputs: percept, a percept indicating the current state s' and reward signal r'
  *   persistent: &pi;, a fixed policy
  *               mdp, an MDP with model P, rewards R, discount &gamma;
  *               U, a table of utilities, initially empty
  *               N<sub>sa</sub>, a table of frequencies for state-action pairs, initially zero
  *               N<sub>s'|sa</sub>, a table of outcome frequencies given state-action pairs, initially zero
  *               s, a, the previous state and action, initially null
  *
  *   if s' is new then U[s'] &larr; r'; R[s'] &larr; r'
  *   if s is not null then
  *     increment N<sub>sa</sub>[s, a] and N<sub>s'|sa</sub>[s', s, a]
  *     for each t such that N<sub>s'|sa</sub>[t, s, a] is nonzero do
  *       P(t | s, a) &larr; N<sub>s'|sa</sub>[t, s, a] / N<sub>sa</sub>[s, a]
  *   U &larr; POLICY-EVALUATION(&pi;, U, mdp)
  *   if s'.TERMINAL? then s, a &larr; null else s, a &larr; s', &pi;[s']
  *   return a
  * </pre>
  *
  * Figure 21.2 (3rd edition; 22.2 in the 4th edition, as PASSIVE-ADP-LEARNER).
  *
  * The 4th edition attaches the rewards to the transitions, R[s, a, s'], and starts the utility of a new state at
  * 0; here, as in the 3rd edition and in [[RLEnvironment]], the reward is that of the state, so the utilities
  * learned in the 4 x 3 world are those of figure 17.3. The model P is kept as the outcome counts, from which
  * POLICY-EVALUATION reads the probabilities; it is the simplified value determination of section 17.3 (modified
  * policy iteration), k sweeps of U(s) &larr; R(s) + &gamma; &sum;<sub>t</sub> P(t | s, &pi;(s)) U(t) over the
  * states seen so far, starting from the current U. A state whose action has no observed outcome yet keeps U(s) =
  * R(s), and so does a terminal state. The action is None in a terminal state and in a state outside the policy.
  *
  * @author Donato Meoli
  */
final class PassiveADPAgent[S, A](pi: Map[S, A], isTerminal: S => Boolean, gamma: Double, k: Int = 20)
    extends StatelessAgent[StateReward[S], Option[A], PassiveADPAgentState[S, A]] {

  def policyEvaluation(u: Map[S, Double], state: PassiveADPAgentState[S, A]): Map[S, Double] = {
    def sweep(current: Map[S, Double]): Map[S, Double] = current.map {
      case (s, _) =>
        val expected = for {
          a        <- pi.get(s).filterNot(_ => isTerminal(s))
          n        <- state.nsa.get((s, a))
          outcomes <- state.nsPrimeGivenSa.get((s, a))
        } yield outcomes.map { case (t, count) => count.toDouble / n * current.getOrElse(t, 0.0) }.sum
        s -> (state.r(s) + expected.fold(0.0)(gamma * _))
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

      val evaluated = counted.copy(u = policyEvaluation(counted.u, counted))
      val action    = if (isTerminal(sPrime)) None else pi.get(sPrime)
      (action, evaluated.copy(s = action.map(_ => sPrime), a = action))
  }
}

/** The persistent state of [[PassiveADPAgent]]: the utilities U, the rewards R of the states seen, the counts
  * N<sub>sa</sub> and N<sub>s'|sa</sub> (indexed by the pair (s, a) and then by s'), and the previous state and
  * action.
  */
final case class PassiveADPAgentState[S, A](
    u: Map[S, Double],
    r: Map[S, Double],
    nsa: Map[(S, A), Int],
    nsPrimeGivenSa: Map[(S, A), Map[S, Int]],
    s: Option[S],
    a: Option[A]
)

object PassiveADPAgentState {
  def apply[S, A]: PassiveADPAgentState[S, A] =
    new PassiveADPAgentState[S, A](Map.empty, Map.empty, Map.empty, Map.empty, None, None)
}
