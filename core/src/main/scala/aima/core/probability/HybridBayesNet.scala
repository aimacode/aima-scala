package aima.core.probability

/** The conditional distributions of the hybrid Bayesian networks of section 14.3 (3rd edition; 13.2.3 in the 4th
  * edition), after `gaussian_probability`, `logistic_probability` and `ContinuousBayesNode` of aima-python. The
  * parameters of a node are chosen by the values of its discrete parents, and the values of its continuous parents
  * h<sub>i</sub> enter the distribution.
  *
  * @author Donato Meoli
  */
sealed trait HybridDistribution

/** The linear Gaussian distribution of a continuous variable, P(x | h) = N(x; &sum;<sub>i</sub> a<sub>i</sub>
  * h<sub>i</sub> + b, &sigma;<sup>2</sup>).
  */
final case class LinearGaussian(a: Map[String, Double], b: Double, sigma: Double) extends HybridDistribution {

  /** The density of the value given the values of the continuous parents. */
  def density(continuousParents: Map[String, Double], value: Double): Double = {
    val mean = continuousParents.map { case (h, v) => a(h) * v }.sum + b
    val z    = (value - mean) / sigma
    math.exp(-0.5 * z * z) / (sigma * math.sqrt(2.0 * math.Pi))
  }
}

/** The logit distribution of a Boolean variable with continuous parents, a soft threshold at &mu; of width
  * &sigma;: P(true | h) = 1 / (1 + exp(k &prod;<sub>i</sub> (h<sub>i</sub> &minus; &mu;)/&sigma;)), which decreases
  * with the parents, as the probability of buying decreases with the cost in the book. As in aima-python, the
  * slope k = 4/&radic;(2&pi;) is that of the probit distribution at the threshold, so that the logit approximates
  * the probit.
  */
final case class Logit(mu: Double, sigma: Double) extends HybridDistribution {

  def probability(continuousParents: Map[String, Double], value: Boolean): Double = {
    val x     = continuousParents.values.map(h => (h - mu) / sigma).product
    val pTrue = 1.0 / (1.0 + math.exp(4.0 / math.sqrt(2.0 * math.Pi) * x))
    if (value) pTrue else 1.0 - pTrue
  }
}

/** A node of a hybrid Bayesian network, with its discrete and its continuous parents, and the distribution chosen
  * by the values of the discrete parents (in their order).
  */
final case class HybridNode[V](
    variable: String,
    discreteParents: List[RandomVariable[V]],
    continuousParents: List[String],
    distributions: Map[List[V], HybridDistribution]
) {

  /** The density of the value of a continuous node, or the probability of the value of a Boolean one, given the
    * values of the parents.
    */
  def p(value: Either[Double, Boolean], discrete: Event[V], continuous: Map[String, Double]): Double =
    (distributions(discreteParents.map(discrete)), value) match {
      case (g: LinearGaussian, Left(x)) => g.density(continuous, x)
      case (l: Logit, Right(b))         => l.probability(continuous, b)
      case _                            => throw new IllegalArgumentException(s"$value is not a value of $variable")
    }
}
