package aima.core.probability.decision

import aima.core.agent.StatelessAgent
import aima.core.probability.{Event, RandomVariable}

import scala.math.Ordering.Double.TotalOrdering

/** An action of the information-gathering agent: a request for the value of an observable variable, or an action
  * of the decision network.
  *
  * @author Donato Meoli
  */
sealed trait InformationGatheringAction[V, A]
final case class Request[V, A](variable: RandomVariable[V]) extends InformationGatheringAction[V, A]
final case class Decide[V, A](action: A)                     extends InformationGatheringAction[V, A]

/**
  * <pre>
  * function INFORMATION-GATHERING-AGENT(percept) returns an action
  *   persistent: D, a decision network
  *
  *   integrate percept into D
  *   j &larr; the value that maximizes VPI(E<sub>j</sub>) / C(E<sub>j</sub>)
  *   if VPI(E<sub>j</sub>) &gt; C(E<sub>j</sub>)
  *     then return Request(E<sub>j</sub>)
  *   else return the best action from D
  * </pre>
  *
  * Figure 16.9 (3rd edition; 16.9 in the 4th edition).
  *
  * The decision network is fixed and its evidence is the state of the agent: a percept is an event (e.g., the
  * answer to a request) that is added to the evidence. The candidates E<sub>j</sub> are the observable variables
  * that are not yet in the evidence, and the costs C(E<sub>j</sub>) must be positive.
  */
final class InformationGatheringAgent[V, A](
    decisionNetwork: DecisionNetwork[V, A],
    observables: List[RandomVariable[V]],
    cost: RandomVariable[V] => Double
) extends StatelessAgent[Event[V], InformationGatheringAction[V, A], Event[V]] {

  override val agentFunction: AgentFunction = {
    case (percept, priorEvidence) =>
      val e = priorEvidence ++ percept
      val action: InformationGatheringAction[V, A] = observables.filterNot(e.contains) match {
        case Nil => Decide[V, A](decisionNetwork.bestAction(e))
        case candidates =>
          val j = candidates.maxBy(v => decisionNetwork.vpi(v, e) / cost(v))
          if (decisionNetwork.vpi(j, e) > cost(j)) Request[V, A](j) else Decide[V, A](decisionNetwork.bestAction(e))
      }
      (action, e)
  }
}
