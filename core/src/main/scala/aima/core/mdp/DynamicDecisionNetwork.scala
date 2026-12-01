package aima.core.mdp

import scala.math.Ordering.Double.TotalOrdering

/** A partially observable decision process as a dynamic decision network unrolls it: states, actions, percepts, the
  * transition model P(s&prime; | s, a), a sensor model P(e | s&prime;, a) that may depend on the action (an action
  * may be a sensing action), the expected reward R(s, a) of doing a in s and the discount factor &gamma;.
  *
  * @author Donato Meoli
  */
final case class DecisionProcess[S, A, E](
    states: List[S],
    actions: List[A],
    percepts: List[E],
    transition: (S, A) => List[(S, Double)],
    sensor: (E, S, A) => Double,
    reward: (S, A) => Double,
    gamma: Double
)

object DecisionProcess {

  /** The decision process of a [[POMDP]], whose sensor model does not depend on the action and whose rewards
    * R(s) belong to the states.
    */
  def apply[S, A, E](pomdp: POMDP[S, A, E]): DecisionProcess[S, A, E] =
    new DecisionProcess[S, A, E](
      pomdp.states,
      pomdp.actions,
      pomdp.percepts,
      pomdp.transition,
      (e, s, _) => pomdp.sensor(e, s),
      (s, _) => pomdp.reward(s),
      pomdp.gamma
    )
}

/** Online decision making in a POMDP with a dynamic decision network: the network is projected depth steps into
  * the future and solved by expectimax search on the belief states, as in the look-ahead tree of figure 17.11
  * (3rd edition; section 17.5 and figure 17.14 in the 4th edition). The decision nodes are belief states and the
  * chance nodes branch over the percepts, with the belief state updated along each branch by the filtering of
  * equation 17.11 (3rd edition; 17.17 in the 4th edition):
  *
  * b&prime;(s&prime;) = &alpha; P(e | s&prime;) &sum;<sub>s</sub> P(s&prime; | s, a) b(s).
  *
  * The utility of a leaf is 0, so the value of an action is the expected discounted reward over the horizon. After
  * `update_belief` and `pomdp_lookahead` of aima-python.
  */
object DynamicDecisionNetwork {

  type Belief[S] = Map[S, Double]

  /** The belief state predicted after doing a in b: b(s&prime;) = &sum;<sub>s</sub> P(s&prime; | s, a) b(s). */
  def predict[S, A, E](process: DecisionProcess[S, A, E], b: Belief[S], a: A): Belief[S] =
    process.states
      .flatMap(s => process.transition(s, a).map { case (sPrime, p) => (sPrime, p * b.getOrElse(s, 0.0)) })
      .groupMapReduce(_._1)(_._2)(_ + _)

  /** The belief state after doing a in b and perceiving e (the predicted one if e has probability 0). */
  def updateBelief[S, A, E](process: DecisionProcess[S, A, E], b: Belief[S], a: A, e: E): Belief[S] = {
    val predicted = predict(process, b, a)
    val weighted  = predicted.map { case (s, p) => (s, process.sensor(e, s, a) * p) }
    val total     = weighted.values.sum
    if (total > 0.0) weighted.map { case (s, p) => (s, p / total) } else predicted
  }

  /** The expected discounted reward of doing a in b and then acting optimally for depth &minus; 1 more steps. */
  def qValue[S, A, E](process: DecisionProcess[S, A, E], b: Belief[S], a: A, depth: Int): Double = {
    val reward    = b.map { case (s, p) => p * process.reward(s, a) }.sum
    val predicted = predict(process, b, a)
    val future = process.percepts.map { e =>
      val pe = predicted.map { case (s, p) => p * process.sensor(e, s, a) }.sum
      if (pe > 0.0) pe * utility(process, updateBelief(process, b, a, e), depth - 1) else 0.0
    }.sum
    reward + process.gamma * future
  }

  /** The value of the belief state with depth steps to go, 0 at the leaves. */
  def utility[S, A, E](process: DecisionProcess[S, A, E], b: Belief[S], depth: Int): Double =
    if (depth <= 0) 0.0 else process.actions.map(qValue(process, b, _, depth)).max

  /** The action with the highest expected discounted reward over the next depth steps (the first one on ties). */
  def lookahead[S, A, E](process: DecisionProcess[S, A, E], b: Belief[S], depth: Int): A =
    process.actions.maxBy(qValue(process, b, _, depth))
}
