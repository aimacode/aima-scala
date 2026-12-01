package aima.core.exercises

import aima.core.learning.{
  AdaBoost,
  DataSet,
  Ensembles,
  ExpectationMaximization,
  HiddenClassNaiveBayes,
  LinearRegression,
  NaiveBayes,
  Restaurant
}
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
    // as in the community answer: the closed forms of theta_1 and theta_2
    w(0) must beCloseTo(offset, 1e-6)
    w(1) must beCloseTo(slope, 1e-6)
    val (u0, u1) = LinearRegression.univariate(points)
    List(u0, u1).sorted.zip(List(offset, slope).sorted).forall { case (a, b) => math.abs(a - b) < 1e-6 } must beTrue
    slope must beCloseTo(3.0, 0.1)
  }

  // 20-Learning-Probabilistic-Models/ex_3
  "ch20_ex3: Ann sells the bag unopened up to 16 candies, and from 17 unwraps until the first lime" in {
    val prior            = Map(0.0 -> 0.1, 0.25 -> 0.2, 0.5 -> 0.4, 0.75 -> 0.2, 1.0 -> 0.1) // hypotheses by lime fraction
    val (ca, la, cb, lb) = (2.0, 1.0, 1.0, 4.0)
    // the expected utility to Ann of the optimal stopping policy for a bag of n candies
    def value(n: Int): Double = {
      val memo = scala.collection.mutable.Map.empty[(Int, Int), Double]
      def v(cherries: Int, limes: Int): Double = memo.get((cherries, limes)).getOrElse {
        val left = n - cherries - limes
        val result = if (left == 0) 0.0
        else {
          val weights = prior.map { case (t, p) => t -> p * math.pow(t, limes.toDouble) * math.pow(1 - t, cherries.toDouble) }
          val pLime   = weights.map { case (t, w) => w * t }.sum / weights.values.sum
          val sell    = left * (cb + (lb - cb) * pLime)
          val unwrap  = (if (pLime > 0) pLime * (la + v(cherries, limes + 1)) else 0.0) +
            (if (pLime < 1) (1 - pLime) * (ca + v(cherries + 1, limes)) else 0.0)
          math.max(sell, unwrap)
        }
        memo((cherries, limes)) = result
        result
      }
      v(0, 0)
    }
    List(10, 16).forall(n => math.abs(value(n) - 2.5 * n) < 1e-9) must beTrue // as in the community answer: sell unopened
    List(17, 20, 40).forall(n => math.abs(value(n) - (2.6 * n - 1.63)) < 0.01) must beTrue // as in the community answer: unwrap until the first lime
    math.round(value(20) * 100) must beEqualTo(5037L) // as in the community answer
  }

  // 20-Learning-Probabilistic-Models/ex_8
  "ch20_ex8: the beta distribution has mean a / (a + b) and mode (a - 1) / (a + b - 2)" in {
    // part (c): the interior mode (a - 1) / (a + b - 2), on a grid
    List((2.0, 3.0), (4.5, 2.0), (7.0, 7.0)).forall {
      case (a, b) =>
        val grid    = (0 to 100000).map(i => 1e-6 + i * (1 - 2e-6) / 100000)
        val density = grid.map(t => math.pow(t, a - 1) * math.pow(1 - t, b - 1))
        math.abs(grid(density.indexOf(density.max)) - (a - 1) / (a + b - 2)) < 1e-4 // as in the community answer
    } must beTrue
    // part (d): Gamma(2 eps) / Gamma(eps)^2 is about eps / 2, by Gamma(x) = Gamma(x + 1) / x and Gamma(1 + x) ~ 1
    val eps = 1e-3
    def gammaNearZero(x: Double): Double = {
      // Gamma(1 + x) by the series exp(-gamma x + zeta(2) x^2 / 2), enough for x of order 1e-3
      val eulerGamma = 0.5772156649015329
      math.exp(-eulerGamma * x + math.Pi * math.Pi / 12 * x * x) / x
    }
    math.abs(gammaNearZero(2 * eps) / math.pow(gammaNearZero(eps), 2) / (eps / 2) - 1) must beLessThan(0.01) // as in the community answer
    (1 + eps) / (1 + 2 * eps) must beGreaterThan(0.99) // the posterior mean after one head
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

  import Exercises20Partial._

  // 20-Learning-Probabilistic-Models/ex_1
  "ch20_ex1: Bayesian learning from the candies concentrates on the hypothesis that made them" in {
    val random = new Random(201L)
    limes.indices.forall { i =>
      val (posterior, lime) = bayesCandy(List.fill(100)(random.nextDouble() < limes(i))).last
      posterior(i) > 0.9 && math.abs(posterior.sum - 1) < 1e-4 && math.abs(lime - limes(i)) < 0.05
    } must beTrue
  }

  // 20-Learning-Probabilistic-Models/ex_2
  "ch20_ex2: the MAP and the maximum-likelihood predictions approach the Bayesian one" in {
    val random = new Random(202L)
    limes.indices.forall { i =>
      val data              = List.fill(100)(random.nextDouble() < limes(i))
      val (posterior, lime) = bayesCandy(data).last
      val map               = posterior.indexOf(posterior.max)
      val nl                = data.count(b => b)
      val logLikelihood = limes.map { q =>
        (if (nl > 0) nl * math.log(q) else 0.0) + (if (data.size - nl > 0) (data.size - nl) * math.log(1 - q) else 0.0)
      }
      val ml = logLikelihood.indexOf(logLikelihood.max)
      map == i && ml == i && math.abs(limes(map) - lime) < 0.05 && math.abs(limes(ml) - lime) < 0.05
    } must beTrue
  }

  // 20-Learning-Probabilistic-Models/ex_5
  "ch20_ex5: boosting naive Bayes on the restaurant data does not do worse than naive Bayes alone" in {
    val restaurant = Restaurant.dataSet
    val single     = DataSet.errorRate(NaiveBayes.discrete(restaurant), restaurant.examples, restaurant.target)
    val weighted   = Ensembles.weightedLearner(NaiveBayes.discrete, new Random(205L))
    val boosted    = AdaBoost(restaurant, (d, w) => weighted(d, w.toList), 5)
    val boostedErr = DataSet.errorRate(boosted, restaurant.examples, restaurant.target)
    single must beLessThan(0.5)
    boostedErr must beLessThan(0.5)
    boostedErr must beLessThanOrEqualTo(single)
  }
}

/** The candy bags of chapter 20: the lime fraction and the prior of each hypothesis. */
object Exercises20Partial {
  val limes: List[Double]  = List(0.0, 0.25, 0.5, 0.75, 1.0)
  val priors: List[Double] = List(0.1, 0.2, 0.4, 0.2, 0.1)

  /** The posteriors of the hypotheses after each candy, and the probability that the next one is lime. */
  def bayesCandy(data: List[Boolean]): List[(List[Double], Double)] =
    data.scanLeft(priors) { (post, lime) =>
      val unnormalized = post.zip(limes).map { case (p, q) => p * (if (lime) q else 1 - q) }
      unnormalized.map(_ / unnormalized.sum)
    }.tail.map(post => (post, post.zip(limes).map { case (p, q) => p * q }.sum))
}
