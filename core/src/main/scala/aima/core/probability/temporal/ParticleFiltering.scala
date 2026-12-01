package aima.core.probability.temporal

import aima.core.probability.Distribution

import scala.annotation.tailrec
import scala.util.Random

/**
  * <pre>
  * function PARTICLE-FILTERING(e, N, dbn) returns a set of samples for the next time step
  *   inputs: e, the new incoming evidence
  *           N, the number of samples to be maintained
  *           dbn, a DBN defined by P(X<sub>0</sub>), P(X<sub>1</sub> | X<sub>0</sub>), and P(E<sub>1</sub> | X<sub>1</sub>)
  *   persistent: S, a vector of samples of size N, initially generated from P(X<sub>0</sub>)
  *   local variables: W, a vector of weights of size N
  *
  *   for i = 1 to N do
  *     S[i] &larr; sample from P(X<sub>1</sub> | X<sub>0</sub> = S[i])  // step 1
  *     W[i] &larr; P(e | X<sub>1</sub> = S[i])                 // step 2
  *   S &larr; WEIGHTED-SAMPLE-WITH-REPLACEMENT(N, S, W)  // step 3
  *   return S
  * </pre>
  *
  * Figure 15.17 (3rd edition; 14.17 in the 4th edition).
  *
  * The DBN is a hidden Markov model, i.e., a DBN with a single discrete state variable, and a sample is a state.
  * The persistent S is passed in and returned: [[initialSamples]] generates it from the prior. The weighted sampling
  * with replacement takes O(N log N) time, by binary search on the cumulative weights.
  *
  * @author Donato Meoli
  */
object ParticleFiltering {

  def apply[E](e: E, n: Int, dbn: HiddenMarkovModel[E], samples: Vector[Int], random: Random): Vector[Int] = {
    val moved   = samples.map(s => sample(dbn.transition(s), random))
    val weights = moved.map(s => dbn.sensor(e)(s))
    weightedSampleWithReplacement(n, moved, weights, random)
  }

  def initialSamples[E](n: Int, dbn: HiddenMarkovModel[E], random: Random): Vector[Int] =
    Vector.fill(n)(sample(dbn.prior, random))

  /** The estimate of P(X<sub>t</sub>) given by the samples: the fraction of samples in each state. */
  def estimate[E](samples: Vector[Int], dbn: HiddenMarkovModel[E]): Vector[Double] =
    Vector.tabulate(dbn.numberOfStates)(i => samples.count(_ == i).toDouble / samples.size)

  /** N samples drawn with replacement from population, each with probability proportional to its weight. */
  def weightedSampleWithReplacement[A](
      n: Int,
      population: Vector[A],
      weights: Vector[Double],
      random: Random
  ): Vector[A] = {
    val cumulative = weights.scanLeft(0.0)(_ + _).tail
    val total      = cumulative.last

    // the first index whose cumulative weight exceeds r
    @tailrec def search(lo: Int, hi: Int, r: Double): Int =
      if (lo >= hi) lo
      else {
        val mid = (lo + hi) / 2
        if (cumulative(mid) > r) search(lo, mid, r) else search(mid + 1, hi, r)
      }

    Vector.fill(n)(population(search(0, population.size - 1, random.nextDouble() * total)))
  }

  private def sample(distribution: Vector[Double], random: Random): Int =
    Distribution.sample(distribution.zipWithIndex.map(_.swap).toList, random)
}
