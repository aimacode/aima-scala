package aima.core

/** Discrete probability: random variables with finite domains, Bayesian networks and the inference algorithms of
  * chapter 14 (3rd edition; 13 in the 4th edition).
  */
package object probability {

  /** An assignment of values to some random variables, e.g., the evidence of a query or a sample of a network. */
  type Event[V] = Map[RandomVariable[V], V]

  /** A distribution over the values of a random variable, from each value to its probability. */
  type Distribution[V] = Map[V, Double]
}
