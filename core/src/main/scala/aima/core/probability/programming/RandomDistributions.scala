package aima.core.probability.programming

import aima.core.probability.Distribution

import scala.annotation.tailrec
import scala.util.Random

/**
 * The elementary distributions that the generative programs of chapter 15 (4th edition) draw from.
 *
 * @author Donato Meoli
 */
object RandomDistributions {

  def boolean(p: Double, random: Random): Boolean = random.nextDouble() < p

  def uniformReal(a: Double, b: Double, random: Random): Double = a + (b - a) * random.nextDouble()

  def uniformChoice[A](values: Seq[A], random: Random): A = values(random.nextInt(values.size))

  /** A value drawn from the given (value, probability) pairs, in their order. */
  def categorical[A](probabilities: List[(A, Double)], random: Random): A =
    Distribution.sample(probabilities, random)

  def normal(mean: Double, standardDeviation: Double, random: Random): Double =
    mean + standardDeviation * random.nextGaussian()

  def exponential(rate: Double, random: Random): Double = -math.log(1.0 - random.nextDouble()) / rate

  def laplace(location: Double, scale: Double, random: Random): Double = {
    val u = random.nextDouble() - 0.5
    location - scale * math.signum(u) * math.log(1.0 - 2.0 * math.abs(u))
  }

  /** The number of arrivals of rate 1 within time lambda, i.e., a Poisson(lambda) count; it takes O(lambda) time
    * and, unlike Knuth's product of uniforms, does not underflow for a large lambda.
    */
  def poisson(lambda: Double, random: Random): Int = {
    @tailrec def count(k: Int, time: Double): Int = {
      val next = time + exponential(1.0, random)
      if (next > lambda) k else count(k + 1, next)
    }
    count(0, 0.0)
  }

  /** The order-of-magnitude distribution OM(a, b) of section 15.2: a discrete log-normal whose values are about
    * 10<sup>a</sup>, give or take b orders of magnitude.
    */
  def orderOfMagnitude(a: Double, b: Double, random: Random): Int =
    math.round(math.pow(10.0, normal(a, b, random))).toInt

  /** A sample of the multivariate normal with the given mean and a diagonal covariance with the given variances. */
  def diagonalNormal(mean: Vector[Double], variances: Vector[Double], random: Random): Vector[Double] =
    mean.zip(variances).map { case (m, v) => normal(m, math.sqrt(v), random) }
}
