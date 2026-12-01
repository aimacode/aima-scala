package aima.core.probability

import scala.annotation.tailrec
import scala.util.Random

/**
  * <pre>
  * function REJECTION-SAMPLING(X, e, bn, N) returns an estimate of P(X | e)
  *   inputs: X, the query variable
  *           e, observed values for variables E
  *           bn, a Bayesian network
  *           N, the total number of samples to be generated
  *   local variables: C, a vector of counts for each value of X, initially zero
  *
  *   for j = 1 to N do
  *     x &larr; PRIOR-SAMPLE(bn)
  *     if x is consistent with e then
  *       C[j] &larr; C[j]+1 where x<sub>j</sub> is the value of X in x
  *   return NORMALIZE(C)
  * </pre>
  *
  * Figure 14.14 (3rd edition; 13.17 in the 4th edition).
  *
  * If no sample is consistent with e, the counts are all zero and the estimate is undefined (NaN).
  *
  * @author Donato Meoli
  */
object RejectionSampling {

  def apply[V](x: RandomVariable[V], e: Event[V], bn: BayesNet[V], n: Int, random: Random): Distribution[V] = {
    @tailrec def loop(j: Int, counts: Map[V, Double]): Map[V, Double] =
      if (j > n) counts
      else {
        val sample = PriorSample(bn, random)
        if (isConsistent(sample, e)) loop(j + 1, counts.updated(sample(x), counts(sample(x)) + 1.0))
        else loop(j + 1, counts)
      }

    Distribution.normalize(loop(1, x.domain.map(v => (v, 0.0)).toMap))
  }

  def isConsistent[V](event: Event[V], e: Event[V]): Boolean =
    e.forall { case (variable, value) => event.get(variable).contains(value) }
}
