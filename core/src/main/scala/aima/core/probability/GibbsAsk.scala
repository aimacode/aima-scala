package aima.core.probability

import scala.annotation.tailrec
import scala.util.Random

/**
  * <pre>
  * function GIBBS-ASK(X, e, bn, N) returns an estimate of P(X | e)
  *   local variables: C, a vector of counts for each value of X, initially zero
  *                    Z, the nonevidence variables in bn
  *                    x, the current state of the network, initialized from e
  *
  *   initialize x with random values for the variables in Z
  *   for k = 1 to N do
  *     choose any variable Z<sub>i</sub> from Z according to any distribution &rho;(i)
  *     set the value of Z<sub>i</sub> in x by sampling from P(Z<sub>i</sub> | mb(Z<sub>i</sub>))
  *     C[j] &larr; C[j] + 1 where x<sub>j</sub> is the value of X in x
  *   return NORMALIZE(C)
  * </pre>
  *
  * Figure 14.16 (3rd edition; 13.20 in the 4th edition).
  *
  * As in the 4th edition, Z<sub>i</sub> is chosen uniformly at random (the 3rd edition cycles through Z). When the
  * query variable is in e, it is not in Z and keeps its observed value, so that the estimate is the point mass on it.
  * P(Z<sub>i</sub> | mb(Z<sub>i</sub>)) is proportional to P(z<sub>i</sub> | parents(Z<sub>i</sub>)) times the
  * product of P(y<sub>j</sub> | parents(Y<sub>j</sub>)) over the children Y<sub>j</sub> of Z<sub>i</sub> (equation
  * 14.12 of the 3rd edition).
  *
  * @author Donato Meoli
  */
object GibbsAsk {

  def apply[V](x: RandomVariable[V], e: Event[V], bn: BayesNet[V], n: Int, random: Random): Distribution[V] = {
    val z = bn.variables.filterNot(e.contains).toVector
    val initial = z.foldLeft(e) { (state, variable) =>
      state.updated(variable, variable.domain(random.nextInt(variable.domain.size)))
    }

    @tailrec def loop(k: Int, state: Event[V], counts: Map[V, Double]): Map[V, Double] =
      if (k > n) counts
      else {
        // with every variable observed, Z is empty and the state never changes
        val next =
          if (z.isEmpty) state
          else {
            val zi = z(random.nextInt(z.size))
            state.updated(zi, markovBlanketSample(zi, state, bn, random))
          }
        loop(k + 1, next, counts.updated(next(x), counts(next(x)) + 1.0))
      }

    Distribution.normalize(loop(1, initial, x.domain.map(v => (v, 0.0)).toMap))
  }

  /** A sample of variable from P(variable | mb(variable)), with its Markov blanket taking its values from state. */
  def markovBlanketSample[V](variable: RandomVariable[V], state: Event[V], bn: BayesNet[V], random: Random): V = {
    val node     = bn.node(variable)
    val children = bn.children(variable)
    Distribution.sample(variable.domain.map { v =>
      val extended = state.updated(variable, v)
      (v, node.p(v, extended) * children.map(child => child.p(extended(child.variable), extended)).product)
    }, random)
  }
}
