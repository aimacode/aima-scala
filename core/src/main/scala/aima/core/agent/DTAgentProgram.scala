package aima.core.agent

import Ordering.Double.TotalOrdering

/**
  * The persistent state of a decision-theoretic agent: its belief state, a probability distribution over the states
  * of the world, and its last action.
  */
final case class DTAgentState[STATE, ACTION](beliefState: Map[STATE, Double], action: Option[ACTION])

/**
  * <pre>
  * function DT-AGENT(percept) returns an action
  *   persistent: belief_state, probabilistic beliefs about the current state of the world
  *               action, the agent's action
  *
  *   update belief_state based on action and percept
  *   calculate outcome probabilities for actions,
  *     given action descriptions and current belief_state
  *   select action with highest expected utility
  *     given probabilities of outcomes and utility information
  *   return action
  * </pre>
  *
  * Figure 13.1 (3rd edition; 12.1 in the 4th edition): a decision-theoretic agent that selects rational actions.
  *
  * The action descriptions are a transition model P(s' | s, a), the percepts are explained by a sensor model
  * P(e | s), and the belief state is updated by filtering: b'(s') &prop;
  * P(e | s') &Sigma;<sub>s</sub> P(s' | s, a) b(s). The expected utility of an action is
  * &Sigma;<sub>s</sub> b(s) &Sigma;<sub>s'</sub> P(s' | s, a) U(s').
  *
  * @author Donato Meoli
  */
final class DTAgentProgram[PERCEPT, ACTION, STATE](
    actions: List[ACTION],
    transitionModel: (STATE, ACTION) => Map[STATE, Double],
    sensorModel: (PERCEPT, STATE) => Double,
    utility: STATE => Double
) extends StatelessAgent[PERCEPT, ACTION, DTAgentState[STATE, ACTION]] {

  def initialState(beliefState: Map[STATE, Double]): DTAgentState[STATE, ACTION] = DTAgentState(beliefState, None)

  override val agentFunction: AgentFunction = { (percept, state) =>
    val beliefState = updateBeliefState(state.beliefState, state.action, percept)
    val action      = actions.maxBy(expectedUtility(beliefState, _))
    (action, DTAgentState(beliefState, Some(action)))
  }

  def updateBeliefState(b: Map[STATE, Double], action: Option[ACTION], percept: PERCEPT): Map[STATE, Double] = {
    val predicted = action match {
      case None => b
      case Some(a) =>
        b.toList
          .flatMap { case (s, p) => transitionModel(s, a).toList.map { case (next, q) => next -> p * q } }
          .groupMapReduce(_._1)(_._2)(_ + _)
    }
    val weighted = predicted.map { case (s, p) => s -> p * sensorModel(percept, s) }
    val total    = weighted.values.sum
    if (total == 0.0) weighted else weighted.map { case (s, p) => s -> p / total }
  }

  def expectedUtility(b: Map[STATE, Double], a: ACTION): Double =
    b.toList.map {
      case (s, p) => p * transitionModel(s, a).toList.map { case (next, q) => q * utility(next) }.sum
    }.sum
}
