package aima.core.mdp

import scala.math.Ordering.Double.TotalOrdering

/** A Markov decision process (section 17.1) with the rewards R(s, a, s&prime;) of the 4th edition: a finite set of
  * states, an initial state, the actions A(s) applicable in each state (none in a terminal state), the transition
  * model P(s&prime; | s, a) as the list of the successors s&prime; with nonzero probability, the reward of each
  * transition and the discount factor &gamma;. The utility of a terminal state is 0, so a reward collected on
  * reaching a terminal state belongs to the transition into it.
  *
  * @author Donato Meoli
  */
trait MDP[S, A] {
  def states: List[S]
  def initialState: S
  def actions(s: S): List[A]
  def transition(s: S, a: A): List[(S, Double)]
  def reward(s: S, a: A, sPrime: S): Double
  def gamma: Double

  def isTerminal(s: S): Boolean = actions(s).isEmpty
}

object MDP {

  /** The discount factor &gamma; of an MDP must be in [0, 1] (section 17.1); the solvers reject any other value. */
  def requireDiscount[S, A](mdp: MDP[S, A]): Unit =
    require(mdp.gamma >= 0.0 && mdp.gamma <= 1.0, s"the discount factor must be in [0, 1], not ${mdp.gamma}")

  /** Q-VALUE(mdp, s, a, U) = &sum;<sub>s&prime;</sub> P(s&prime; | s, a) [R(s, a, s&prime;) + &gamma;
    * U[s&prime;]].
    */
  def qValue[S, A](mdp: MDP[S, A], s: S, a: A, u: Map[S, Double]): Double =
    mdp.transition(s, a).map { case (sPrime, p) => p * (mdp.reward(s, a, sPrime) + mdp.gamma * u(sPrime)) }.sum

  /** The policy that is greedy for the utilities u: in each nonterminal state, an action with the highest
    * Q-value (the first one of A(s) on ties).
    */
  def bestPolicy[S, A](mdp: MDP[S, A], u: Map[S, Double]): Map[S, A] =
    mdp.states.filterNot(mdp.isTerminal).map(s => (s, mdp.actions(s).maxBy(qValue(mdp, s, _, u)))).toMap
}
