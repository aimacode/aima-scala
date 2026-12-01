package aima.core.mdp

import scala.annotation.tailrec
import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
  * <pre>
  * function POLICY-ITERATION(mdp) returns a policy
  *   inputs: mdp, an MDP with states S, actions A(s), transition model P(s&prime; | s, a)
  *   local variables: U, a vector of utilities for states in S, initially zero
  *                    &pi;, a policy vector indexed by state, initially random
  *
  *   repeat
  *     U &larr; POLICY-EVALUATION(&pi;, U, mdp)
  *     unchanged? &larr; true
  *     for each state s in S do
  *       a* &larr; argmax<sub>a &isin; A(s)</sub> Q-VALUE(mdp, s, a, U)
  *       if Q-VALUE(mdp, s, a*, U) &gt; Q-VALUE(mdp, s, &pi;[s], U) then
  *         &pi;[s] &larr; a*; unchanged? &larr; false
  *   until unchanged?
  *   return &pi;
  * </pre>
  *
  * Figure 17.7 (3rd edition; 17.9 in the 4th edition).
  *
  * The initial policy is drawn with random and is defined on the nonterminal states. POLICY-EVALUATION is the
  * approximate one of modified policy iteration: k simplified Bellman updates U[s] &larr; Q-VALUE(mdp, s, &pi;[s], U),
  * starting from the utilities of the previous iteration; unlike solving the linear equations exactly, this also
  * works with &gamma; = 1 and a policy that never reaches a terminal state.
  *
  * @author Donato Meoli
  */
object PolicyIteration {

  def apply[S, A](mdp: MDP[S, A], random: Random, k: Int = 20): Map[S, A] = {
    MDP.requireDiscount(mdp)
    val nonterminal = mdp.states.filterNot(mdp.isTerminal)
    val initial = nonterminal.map { s =>
      val as = mdp.actions(s)
      (s, as(random.nextInt(as.size)))
    }.toMap

    @tailrec def loop(pi: Map[S, A], u: Map[S, Double]): Map[S, A] = {
      val evaluated = policyEvaluation(pi, u, mdp, k)
      val improved = nonterminal.foldLeft(pi) { (policy, s) =>
        val best = mdp.actions(s).maxBy(MDP.qValue(mdp, s, _, evaluated))
        if (MDP.qValue(mdp, s, best, evaluated) > MDP.qValue(mdp, s, pi(s), evaluated)) policy.updated(s, best)
        else policy
      }
      if (improved == pi) pi else loop(improved, evaluated)
    }

    loop(initial, mdp.states.map(s => (s, 0.0)).toMap)
  }

  /** k simplified Bellman updates of u for the policy pi; the utility of a state without an action in pi is 0. */
  def policyEvaluation[S, A](pi: Map[S, A], u: Map[S, Double], mdp: MDP[S, A], k: Int): Map[S, Double] = {
    @tailrec def loop(i: Int, current: Map[S, Double]): Map[S, Double] =
      if (i >= k) current
      else loop(i + 1, mdp.states.map(s => (s, pi.get(s).fold(0.0)(a => MDP.qValue(mdp, s, a, current)))).toMap)
    loop(0, u)
  }
}
