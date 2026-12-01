package aima.core.probability

import scala.util.Random

/**
  * <pre>
  * function PRIOR-SAMPLE(bn) returns an event sampled from the prior specified by bn
  *   inputs: bn, a Bayesian network specifying joint distribution P(X<sub>1</sub>, &hellip;, X<sub>n</sub>)
  *
  *   x &larr; an event with n elements
  *   for each variable X<sub>i</sub> in X<sub>1</sub>, &hellip;, X<sub>n</sub> do
  *     x[i] &larr; a random sample from P(X<sub>i</sub> | parents(X<sub>i</sub>))
  *   return x
  * </pre>
  *
  * Figure 14.13 (3rd edition; 13.16 in the 4th edition).
  *
  * @author Donato Meoli
  */
object PriorSample {

  def apply[V](bn: BayesNet[V], random: Random): Event[V] =
    bn.nodes.foldLeft(Map.empty[RandomVariable[V], V]) { (x, node) =>
      x.updated(node.variable, node.sample(x, random))
    }
}
