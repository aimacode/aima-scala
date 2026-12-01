package aima.core.probability.decision

import aima.core.probability.{BayesNet, EnumerationAsk, Event, RandomVariable}

import scala.math.Ordering.Double.TotalOrdering

/** A decision network (section 16.5) in which the decision node is a parent of the utility node only: the chance
  * nodes form the Bayesian network, and the utility of an action depends on the values of the utility parents,
  * which it reads from the event it is given (the evidence extended with an assignment of those variables).
  * Inference is by enumeration.
  *
  * @author Donato Meoli
  */
final case class DecisionNetwork[V, A](
    chance: BayesNet[V],
    actions: List[A],
    utilityParents: List[RandomVariable[V]],
    utility: (A, Event[V]) => Double
) {

  /** EU(a | e) = &sum;<sub>s</sub> P(s | e) U(a, s), over the assignments s of the utility parents. */
  def expectedUtility(action: A, e: Event[V]): Double =
    EnumerationAsk.jointAsk(utilityParents, e, chance).map { case (outcome, p) => p * utility(action, outcome) }.sum

  def bestAction(e: Event[V]): A = actions.maxBy(expectedUtility(_, e))

  /** The maximum expected utility MEU(e). */
  def meu(e: Event[V]): Double = expectedUtility(bestAction(e), e)

  /** The value of perfect information of the variable given e:
    * VPI<sub>e</sub>(E<sub>j</sub>) = (&sum;<sub>k</sub> P(E<sub>j</sub> = e<sub>jk</sub> | e)
    * MEU(e, E<sub>j</sub> = e<sub>jk</sub>)) &minus; MEU(e).
    */
  def vpi(variable: RandomVariable[V], e: Event[V]): Double =
    EnumerationAsk(variable, e, chance).map { case (v, p) => p * meu(e.updated(variable, v)) }.sum - meu(e)
}
