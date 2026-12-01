package aima.core.probability

import scala.annotation.tailrec
import scala.util.Random

/**
  * <pre>
  * function LIKELIHOOD-WEIGHTING(X, e, bn, N) returns an estimate of P(X | e)
  *   inputs: X, the query variable
  *           e, observed values for variables E
  *           bn, a Bayesian network specifying joint distribution P(X<sub>1</sub>, &hellip;, X<sub>n</sub>)
  *           N, the total number of samples to be generated
  *   local variables: W, a vector of weighted counts for each value of X, initially zero
  *
  *   for j = 1 to N do
  *     x, w &larr; WEIGHTED-SAMPLE(bn, e)
  *     W[j] &larr; W[j] + w where x<sub>j</sub> is the value of X in x
  *   return NORMALIZE(W)
  *
  * function WEIGHTED-SAMPLE(bn, e) returns an event and a weight
  *   w &larr; 1; x &larr; an event with n elements, with values fixed from e
  *   for i = 1 to n do
  *     if X<sub>i</sub> is an evidence variable with value x<sub>ij</sub> in e
  *       then w &larr; w &times; P(X<sub>i</sub> = x<sub>ij</sub> | parents(X<sub>i</sub>))
  *       else x[i] &larr; a random sample from P(X<sub>i</sub> | parents(X<sub>i</sub>))
  *   return x, w
  * </pre>
  *
  * Figure 14.15 (3rd edition; 13.18 in the 4th edition).
  *
  * @author Donato Meoli
  */
object LikelihoodWeighting {

  def apply[V](x: RandomVariable[V], e: Event[V], bn: BayesNet[V], n: Int, random: Random): Distribution[V] = {
    @tailrec def loop(j: Int, weights: Map[V, Double]): Map[V, Double] =
      if (j > n) weights
      else {
        val (sample, w) = weightedSample(bn, e, random)
        loop(j + 1, weights.updated(sample(x), weights(sample(x)) + w))
      }

    Distribution.normalize(loop(1, x.domain.map(v => (v, 0.0)).toMap))
  }

  def weightedSample[V](bn: BayesNet[V], e: Event[V], random: Random): (Event[V], Double) =
    bn.nodes.foldLeft((e, 1.0)) {
      case ((x, w), node) =>
        e.get(node.variable) match {
          case Some(value) => (x, w * node.p(value, x))
          case None        => (x.updated(node.variable, node.sample(x, random)), w)
        }
    }
}
