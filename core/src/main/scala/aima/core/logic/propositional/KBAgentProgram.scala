package aima.core.logic.propositional

import aima.core.agent.StatelessAgent

/**
  * The persistent state of a knowledge-based agent: its knowledge base and the time counter.
  */
final case class KBAgentState(kb: PropKB, t: Int)

/**
  * <pre>
  * function KB-AGENT(percept) returns an action
  *   persistent: KB, a knowledge base
  *               t, a counter, initially 0, indicating time
  *
  *   TELL(KB, MAKE-PERCEPT-SENTENCE(percept, t))
  *   action &larr; ASK(KB, MAKE-ACTION-QUERY(t))
  *   TELL(KB, MAKE-ACTION-SENTENCE(action, t))
  *   t &larr; t + 1
  *   return action
  * </pre>
  *
  * Figure 7.1 (3rd and 4th edition): a generic knowledge-based agent. A propositional KB answers only yes or no, so
  * ASK(KB, MAKE-ACTION-QUERY(t)) is read here as: the first of the candidate actions whose query sentence the KB
  * entails at time t, or noAction if there is none.
  *
  * @author Donato Meoli
  */
trait KBAgentProgram[PERCEPT, ACTION] extends StatelessAgent[PERCEPT, ACTION, KBAgentState] {

  /** The candidate actions, in order of preference. */
  def actions: List[ACTION]

  /** The action taken when the KB entails none of the action queries. */
  def noAction: ACTION

  def makePerceptSentence(percept: PERCEPT, t: Int): Sentence

  /** The sentence asserting that the given action is the one to do at time t. */
  def makeActionQuery(action: ACTION, t: Int): Sentence

  def makeActionSentence(action: ACTION, t: Int): Sentence

  def initialState(kb: PropKB): KBAgentState = KBAgentState(kb, 0)

  override val agentFunction: AgentFunction = { (percept, state) =>
    val kb     = state.kb.tell(makePerceptSentence(percept, state.t))
    val action = actions.find(a => kb.ask(makeActionQuery(a, state.t))).getOrElse(noAction)
    (action, KBAgentState(kb.tell(makeActionSentence(action, state.t)), state.t + 1))
  }
}
