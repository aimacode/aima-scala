package aima.core.exercises

import aima.core.learning.{DataSet, ExpectationMaximization, HiddenClassNaiveBayes, LinearRegression, NaiveBayes}
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises of chapter 20 (Learning Probabilistic Models) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises20Spec extends Specification {

  // 20-Learning-Probabilistic-Models/ex_6
  "ch20_ex6: the least-squares weights on linear-Gaussian data are the maximum-likelihood ones of the normal equations" in {
    val random = new Random(206L)
    val points = List.fill(200) {
      val x = 10 * random.nextDouble()
      (x, 3.0 * x - 2.0 + random.nextGaussian())
    }
    // the maximum-likelihood estimates of theta_1 and theta_2, by the closed form of the derivatives set to 0
    val n      = points.size.toDouble
    val (sx, sy) = (points.map(_._1).sum, points.map(_._2).sum)
    val sxx    = points.map(p => p._1 * p._1).sum
    val sxy    = points.map(p => p._1 * p._2).sum
    val slope  = (n * sxy - sx * sy) / (n * sxx - sx * sx)
    val offset = (sy - slope * sx) / n
    val w      = LinearRegression.normalEquation(points.map { case (x, y) => (Vector(x), y) })
    w(0) must beCloseTo(offset, 1e-6)
    w(1) must beCloseTo(slope, 1e-6)
    val (u0, u1) = LinearRegression.univariate(points)
    List(u0, u1).sorted.zip(List(offset, slope).sorted).forall { case (a, b) => math.abs(a - b) < 1e-6 } must beTrue
    slope must beCloseTo(3.0, 0.1)
  }

  // 20-Learning-Probabilistic-Models/ex_10
  "ch20_ex10: naive Bayes on the four XOR examples estimates every conditional as 1/2, so the classes tie" in {
    val xor = for { a <- List("0", "1"); b <- List("0", "1") } yield Map("X1" -> a, "X2" -> b, "Y" -> (if (a != b) "1" else "0"))
    val data = DataSet(xor, List("X1", "X2"), "Y")
    // the counts with add-one smoothing: P(Xi = v | Y = y) = (1 + 1) / (2 + 2) for every v and y
    val conditionals = for {
      y <- List("0", "1")
      a <- List("X1", "X2")
      v <- List("0", "1")
    } yield {
      val ofClass = xor.filter(_("Y") == y)
      (1 + ofClass.count(_(a) == v)).toDouble / (2 + ofClass.size)
    }
    conditionals.forall(_ == 0.5) must beTrue
    // with equal priors and equal likelihoods P(Y = 1 | x1, x2) = 1/2, and the classifier answers the same everywhere
    val h = NaiveBayes.discrete(data)
    xor.map(h).distinct.size must beEqualTo(1)
  }

  // 20-Learning-Probabilistic-Models/ex_11
  "ch20_ex11: EM on the candy data never decreases the log likelihood, and a symmetric start is a fixed point" in {
    val random  = new Random(2011L)
    def bag(p: Double): Vector[Vector[Int]] = Vector.fill(300)(Vector.fill(3)(if (random.nextDouble() < p) 1 else 0))
    val candies = bag(0.8) ++ bag(0.3)
    def logLikelihood(m: HiddenClassNaiveBayes): Double =
      candies.map { x =>
        m.weights.indices.map { i =>
          m.weights(i) * x.indices.map(f => if (x(f) == 1) m.probabilities(i)(f) else 1 - m.probabilities(i)(f)).product
        }.sum
      }.map(math.log).sum
    val likelihoods = (1 to 10).map { iterations =>
      logLikelihood(ExpectationMaximization.naiveBayes(candies, 2, new Random(11L), epsilon = -1.0, maxIterations = iterations))
    }
    likelihoods.zip(likelihoods.drop(1)).forall { case (l1, l2) => l2 >= l1 - 1e-9 } must beTrue
    // one EM step from equal priors and equal probabilities p
    val p        = 0.6
    val weights  = Vector(0.5, 0.5)
    val theta    = Vector.fill(2, 3)(p)
    val r        = candies.map { x =>
      val u = weights.indices.map(i => weights(i) * x.indices.map(f => if (x(f) == 1) theta(i)(f) else 1 - theta(i)(f)).product)
      u.map(_ / u.sum)
    }
    val counts   = weights.indices.map(i => r.map(_(i)).sum)
    val newTheta = weights.indices.map(i => (0 until 3).map(f => candies.indices.map(j => r(j)(i) * candies(j)(f)).sum / counts(i)))
    counts.map(_ / candies.size) must beEqualTo(Vector(0.5, 0.5))
    newTheta(0) must beEqualTo(newTheta(1))
  }
}
