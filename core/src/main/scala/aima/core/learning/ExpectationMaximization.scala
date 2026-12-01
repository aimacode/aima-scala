package aima.core.learning

import aima.core.probability.temporal.Matrix

import scala.annotation.tailrec
import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/** A mixture of Gaussians: the weight P(C = i), the mean and the covariance matrix of each component, and the
  * responsibilities p<sub>ij</sub> = P(C = i | x<sub>j</sub>) of the components for the points it was fitted to.
  *
  * @author Donato Meoli
  */
final case class GaussianMixture(
    weights: Vector[Double],
    means: Vector[Vector[Double]],
    covariances: Vector[Vector[Vector[Double]]],
    responsibilities: Vector[Vector[Double]]
)

/** A naive Bayes model with a hidden class: the prior P(C = i) of each class, the probabilities
  * &theta;<sub>if</sub> = P(X<sub>f</sub> = 1 | C = i) of the Boolean features, and the responsibilities.
  */
final case class HiddenClassNaiveBayes(
    weights: Vector[Double],
    probabilities: Vector[Vector[Double]],
    responsibilities: Vector[Vector[Double]]
)

/** The expectation-maximization algorithm for two models with hidden variables: a mixture of Gaussians (section
  * 20.3.1, unsupervised clustering) and a Bayesian network with a hidden variable, the naive Bayes model of the
  * bags of candy (section 20.3.2), in the 3rd and the 4th edition; after `gaussian_mixture_em` and `naive_bayes_em`
  * of aima-python. Each iteration computes the responsibilities (E-step) and re-estimates the parameters as the
  * weighted statistics of the data (M-step), until the log likelihood of the data improves by less than epsilon or
  * the iterations run out. EM never decreases the log likelihood.
  */
object ExpectationMaximization {

  def determinant(m: Vector[Vector[Double]]): Double = {
    // Gaussian elimination with partial pivoting: the product of the pivots, with a sign for each swap
    @tailrec def eliminate(a: Vector[Vector[Double]], col: Int, det: Double): Double =
      if (col == a.size) det
      else {
        val pivot = (col until a.size).maxBy(r => math.abs(a(r)(col)))
        if (a(pivot)(col) == 0.0) 0.0
        else {
          val swapped = a.updated(col, a(pivot)).updated(pivot, a(col))
          val p       = swapped(col)(col)
          val reduced = swapped.indices.toVector.map { r =>
            if (r <= col) swapped(r)
            else {
              val factor = swapped(r)(col) / p
              swapped(r).zip(swapped(col)).map { case (x, y) => x - factor * y }
            }
          }
          eliminate(reduced, col + 1, if (pivot == col) det * p else -det * p)
        }
      }
    eliminate(m, 0, 1.0)
  }

  /** The density of the multivariate normal distribution N(mean, covariance) at x. */
  def multivariateGaussian(mean: Vector[Double], covariance: Vector[Vector[Double]], x: Vector[Double]): Double = {
    val diff = x.zip(mean).map { case (a, b) => a - b }
    val d    = x.size.toDouble
    math.exp(-0.5 * Matrix.dot(diff, Matrix.times(Matrix.inverse(covariance), diff))) /
      math.sqrt(math.pow(2.0 * math.Pi, d) * determinant(covariance))
  }

  /** The sample covariance matrix of the points (with the denominator n &minus; 1). */
  def sampleCovariance(points: Vector[Vector[Double]]): Vector[Vector[Double]] = {
    val n    = points.size.toDouble
    val mean = points.transpose.map(_.sum / n)
    val d    = mean.size
    Vector.tabulate(d, d)((a, b) => points.map(x => (x(a) - mean(a)) * (x(b) - mean(b))).sum / (n - 1.0))
  }

  /** The mixture of k Gaussians fitted to the points by EM. The weights start uniform and the covariances at the
    * sample covariance of all the points; the means start at k of the points, the first one at random and each
    * next one the farthest from those already chosen, which keeps them in different clusters. A small multiple of
    * the identity is added to the covariances to avoid the degenerate maxima of zero variance.
    */
  def gaussianMixture(
      points: Vector[Vector[Double]],
      k: Int,
      random: Random,
      epsilon: Double = 1e-4,
      maxIterations: Int = 100
  ): GaussianMixture = {
    val n = points.size
    val d = points.head.size

    def squaredDistance(a: Vector[Double], b: Vector[Double]): Double =
      a.zip(b).map { case (x, y) => (x - y) * (x - y) }.sum

    val initialMeans = (1 until k).foldLeft(Vector(points(random.nextInt(n)))) { (means, _) =>
      means :+ points.maxBy(x => means.map(squaredDistance(x, _)).min)
    }
    val covariance = sampleCovariance(points)
    val initial =
      GaussianMixture(Vector.fill(k)(1.0 / k), initialMeans, Vector.fill(k)(covariance), Vector.fill(n)(Vector.fill(k)(0.0)))

    def iterate(model: GaussianMixture): (GaussianMixture, Double) = {
      val unnormalized = points.map { x =>
        (0 until k).toVector.map(i => model.weights(i) * multivariateGaussian(model.means(i), model.covariances(i), x))
      }
      val likelihoods = unnormalized.map(_.sum)
      val r           = unnormalized.zip(likelihoods).map { case (row, total) => row.map(_ / total) }
      val counts      = (0 until k).toVector.map(i => r.map(_(i)).sum)
      val means = (0 until k).toVector.map { i =>
        (0 until d).toVector.map(f => points.indices.map(j => r(j)(i) * points(j)(f)).sum / counts(i))
      }
      val covariances = (0 until k).toVector.map { i =>
        Vector.tabulate(d, d) { (a, b) =>
          points.indices.map(j => r(j)(i) * (points(j)(a) - means(i)(a)) * (points(j)(b) - means(i)(b))).sum /
            counts(i) + (if (a == b) 1e-6 else 0.0)
        }
      }
      (GaussianMixture(counts.map(_ / n), means, covariances, r), likelihoods.map(math.log).sum)
    }

    @tailrec def loop(model: GaussianMixture, logLikelihood: Double, iteration: Int): GaussianMixture =
      if (iteration >= maxIterations) model
      else {
        val (next, newLogLikelihood) = iterate(model)
        if (math.abs(newLogLikelihood - logLikelihood) < epsilon) next else loop(next, newLogLikelihood, iteration + 1)
      }

    loop(initial, Double.NegativeInfinity, 0)
  }

  /** The naive Bayes model with a hidden class of k values fitted by EM to the Boolean feature vectors (as 0 and 1).
    * The priors start uniform and the probabilities of the features at random in [0.25, 0.75], since a symmetric
    * start is a fixed point of EM; the probabilities are kept in [10<sup>&minus;9</sup>, 1 &minus;
    * 10<sup>&minus;9</sup>].
    */
  def naiveBayes(
      data: Vector[Vector[Int]],
      k: Int,
      random: Random,
      epsilon: Double = 1e-4,
      maxIterations: Int = 100
  ): HiddenClassNaiveBayes = {
    val n = data.size
    val d = data.head.size
    val initial = HiddenClassNaiveBayes(
      Vector.fill(k)(1.0 / k),
      Vector.fill(k, d)(0.25 + 0.5 * random.nextDouble()),
      Vector.fill(n)(Vector.fill(k)(0.0))
    )

    def iterate(model: HiddenClassNaiveBayes): (HiddenClassNaiveBayes, Double) = {
      val unnormalized = data.map { x =>
        (0 until k).toVector.map { i =>
          model.weights(i) * x.indices.map(f => if (x(f) == 1) model.probabilities(i)(f) else 1.0 - model.probabilities(i)(f)).product
        }
      }
      val likelihoods = unnormalized.map(_.sum)
      val r           = unnormalized.zip(likelihoods).map { case (row, total) => row.map(_ / total) }
      val counts      = (0 until k).toVector.map(i => r.map(_(i)).sum)
      val theta = (0 until k).toVector.map { i =>
        (0 until d).toVector.map { f =>
          val p = data.indices.map(j => r(j)(i) * data(j)(f)).sum / counts(i)
          math.min(1.0 - 1e-9, math.max(1e-9, p))
        }
      }
      (HiddenClassNaiveBayes(counts.map(_ / n), theta, r), likelihoods.map(math.log).sum)
    }

    @tailrec def loop(model: HiddenClassNaiveBayes, logLikelihood: Double, iteration: Int): HiddenClassNaiveBayes =
      if (iteration >= maxIterations) model
      else {
        val (next, newLogLikelihood) = iterate(model)
        if (math.abs(newLogLikelihood - logLikelihood) < epsilon) next else loop(next, newLogLikelihood, iteration + 1)
      }

    loop(initial, Double.NegativeInfinity, 0)
  }
}
