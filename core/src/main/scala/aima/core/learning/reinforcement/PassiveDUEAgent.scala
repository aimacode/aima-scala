package aima.core.learning.reinforcement

import aima.core.agent.StatelessAgent

/** The passive agent of direct utility estimation (section 21.2.1 of the 3rd edition; 22.2.1 in the 4th edition),
  * after `PassiveDUEAgent` of aima-python. The agent follows the fixed policy &pi; and records the states and the
  * rewards of the trial; when the trial ends in a terminal state, the reward-to-go of each visit to a state (the
  * sum of the rewards from that state on, discounted by &gamma;) is a sample of its utility, and the utility U[s] is
  * the average of all the samples of s observed so far. As for the other passive agents, the reward is that of the
  * state, as in the 3rd edition. (aima-python averages the estimate of each trial with the previous estimate,
  * which weighs the last trials more; here every sample has the same weight, as in the book.)
  *
  * @author Donato Meoli
  */
final class PassiveDUEAgent[S, A](pi: Map[S, A], isTerminal: S => Boolean, gamma: Double)
    extends StatelessAgent[StateReward[S], Option[A], PassiveDUEAgentState[S]] {

  override val agentFunction: AgentFunction = {
    case (StateReward(sPrime, rPrime), prior) =>
      val history = (sPrime, rPrime) :: prior.history
      if (isTerminal(sPrime)) {
        // the rewards-to-go of the trial, from its last state back to its first one
        val samples = history.foldLeft((0.0, List.empty[(S, Double)])) {
          case ((toGo, acc), (s, r)) =>
            val value = r + gamma * toGo
            (value, (s, value) :: acc)
        }._2
        val totals = samples.foldLeft(prior.totals) {
          case (t, (s, value)) =>
            val (sum, n) = t.getOrElse(s, (0.0, 0))
            t.updated(s, (sum + value, n + 1))
        }
        (None, PassiveDUEAgentState(totals.map { case (s, (sum, n)) => (s, sum / n) }, totals, Nil))
      } else (pi.get(sPrime), prior.copy(history = history))
  }
}

/** The persistent state of [[PassiveDUEAgent]]: the utilities U, the sum and the number of the samples of each
  * state, and the states and rewards of the current trial, the last one first.
  */
final case class PassiveDUEAgentState[S](u: Map[S, Double], totals: Map[S, (Double, Int)], history: List[(S, Double)])

object PassiveDUEAgentState {
  def apply[S]: PassiveDUEAgentState[S] = new PassiveDUEAgentState[S](Map.empty, Map.empty, Nil)
}
