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
    // as in the community answer: pi = alpha_i = beta_i = 1/2 by the maximum-likelihood counts
    xor.count(_("Y") == "1").toDouble / xor.size must beEqualTo(0.5)
    List("X1", "X2").forall { a =>
      List("1", "0").forall(y => xor.count(e => e("Y") == y && e(a) == "1").toDouble / xor.count(_("Y") == y) == 0.5)
    } must beTrue
    // with equal priors and equal likelihoods P(Y = 1 | x1, x2) = 1/2, and the classifier answers the same everywhere
    val h = NaiveBayes.discrete(data)
    xor.map(h).distinct.size must beEqualTo(1)
  }

  // 20-Learning-Probabilistic-Models/ex_11
  "ch20_ex11: EM on the candy data never decreases the log likelihood, and a symmetric start is a fixed point" in {
    // as in the community answer, on its 1000 candies (cherry, red, holes), with the EM steps of the naive Bayes model
    val candyCounts = List((1, 1, 1) -> 273, (1, 1, 0) -> 93, (1, 0, 1) -> 104, (1, 0, 0) -> 90, (0, 1, 1) -> 79, (0, 1, 0) -> 100,
      (0, 0, 1) -> 94, (0, 0, 0) -> 167)
    val emData = candyCounts.flatMap { case ((a, b, c), n) => List.fill(n)(Vector(a, b, c)) }
    def emLikelihoods(w: Vector[Double], theta: Vector[Vector[Double]], x: Vector[Int]): Vector[Double] =
      w.indices.toVector.map(i => w(i) * x.indices.map(f => if (x(f) == 1) theta(i)(f) else 1 - theta(i)(f)).product)
    def emResponsibilities(w: Vector[Double], theta: Vector[Vector[Double]]): List[Vector[Double]] =
      emData.map { x => val u = emLikelihoods(w, theta, x); u.map(_ / u.sum) }
    def emStep(state: (Vector[Double], Vector[Vector[Double]])): (Vector[Double], Vector[Vector[Double]]) = {
      val r = emResponsibilities(state._1, state._2)
      val n = state._1.indices.toVector.map(i => r.map(_(i)).sum)
      (n.map(_ / emData.size), state._1.indices.toVector.map(i => (0 until 3).toVector.map(f => emData.indices.map(j => r(j)(i) * emData(j)(f)).sum / n(i))))
    }
    def emLogLikelihood(state: (Vector[Double], Vector[Vector[Double]])): Double = emData.map(x => math.log(emLikelihoods(state._1, state._2, x).sum)).sum
    def emRun(start: (Vector[Double], Vector[Vector[Double]]), steps: Int) = Iterator.iterate(start)(emStep).drop(steps).next()
    // c. the bags stay identical, the prior stays where it started, log likelihood -2063.16
    val emSymmetric = emRun((Vector(0.6, 0.4), Vector.fill(2, 3)(0.3)), 20)
    emSymmetric._1.zip(List(0.6, 0.4)).forall { case (a, b) => math.abs(a - b) < 1e-9 } must beTrue
    emSymmetric._2.flatten.zip(List(0.56, 0.545, 0.55, 0.56, 0.545, 0.55)).forall { case (a, b) => math.abs(a - b) < 1e-9 } must beTrue
    math.abs(emLogLikelihood(emSymmetric) - -2063.16) must beLessThan(0.01)
    // b. the first iteration from the starting point of the chapter
    val emStart = (Vector(0.6, 0.4), Vector(Vector.fill(3)(0.6), Vector.fill(3)(0.4)))
    val emFirst = emStep(emStart)
    emFirst._1(0) must beCloseTo(0.6124, 1e-4)
    emFirst._2.flatten.zip(List(0.6684, 0.6483, 0.6558, 0.3887, 0.3817, 0.3827)).forall { case (a, b) => math.abs(a - b) < 1e-4 } must beTrue
    emResponsibilities(emStart._1, emStart._2).map(r => math.round(r(0) * 10000)).distinct.sorted must beEqualTo(List(3077L, 5000L, 6923L, 8351L))
    math.abs(emLogLikelihood(emRun(emStart, 1000)) - -1979.36) must beLessThan(0.01)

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
    // as in the community answer: the all-cherry data of h1 give deterministic curves
    val history = bayesCandy(List.fill(20)(false))
    List(
      1  -> ((List(0.2, 0.3, 0.4, 0.1, 0.0), 0.35)),
      2  -> ((List(0.3077, 0.3462, 0.3077, 0.0385, 0.0), 0.2692)),
      3  -> ((List(0.4211, 0.3553, 0.2105, 0.0132, 0.0), 0.2039)),
      5  -> ((List(0.6244, 0.2963, 0.0780, 0.0012, 0.0), 0.1140)),
      10 -> ((List(0.8956, 0.1009, 0.0035, 0.0, 0.0), 0.0270)),
      20 -> ((List(0.9937, 0.0063, 0.0, 0.0, 0.0), 0.0016))
    ).forall {
      case (n, (expected, lime)) =>
        val (posterior, predicted) = history(n - 1)
        posterior.zip(expected).forall { case (a, b) => math.abs(a - b) < 1e-4 } && math.abs(predicted - lime) < 1e-4 &&
        math.abs(posterior(0) - 0.1 / (0.1 + 0.2 * math.pow(0.75, n.toDouble) + 0.4 * math.pow(0.5, n.toDouble) + 0.2 * math.pow(0.25, n.toDouble))) < 1e-12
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
    // as in the community answer: on the all-cherry data h_ML = h1 from the first candy, while h_MAP is h3, h2 and
    // then h1, predicting lime with probability 0.5, 0.25, 0, 0
    val maps = bayesCandy(List.fill(4)(false)).map { case (posterior, _) => posterior.indexOf(posterior.max) }
    maps must beEqualTo(List(2, 1, 0, 0))
    maps.map(limes) must beEqualTo(List(0.5, 0.25, 0.0, 0.0))
    (1 to 4).toList.map(n => limes.indices.maxBy(k => math.pow(1 - limes(k), n.toDouble))) must beEqualTo(List(0, 0, 0, 0))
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
    // as in the community answer: plain naive Bayes gets 10 of 12 (it misses x4 and x12) and 6 of 12 in leave-one-out;
    // with K = 10 boosting fits all 12 training examples
    val learned = NaiveBayes.discrete(restaurant)
    restaurant.examples.zipWithIndex.collect { case (e, i) if learned(e) != e(restaurant.target) => i + 1 } must beEqualTo(List(4, 12))
    single must beCloseTo(2.0 / 12, 1e-12)
    // with the add-one smoothing of the library 6 of 12 in leave-one-out; with the maximum-likelihood estimates of the
    // answer 7 of 12, 4 of them ties at probability 0 that go to Yes, the first class
    restaurant.examples.indices.count { i =>
      val e = restaurant.examples(i)
      NaiveBayes.discrete(restaurant.withExamples(restaurant.examples.patch(i, Nil, 1)))(e) == e(restaurant.target)
    } must beEqualTo(6)
    val classes = List("Yes", "No")
    def maximumLikelihood(training: List[Map[String, String]])(e: Map[String, String]): String = classes.maxBy { c =>
      val ofClass = training.filter(_(restaurant.target) == c)
      ofClass.size.toDouble / training.size *
        restaurant.attributes.map(a => if (ofClass.isEmpty) 0.0 else ofClass.count(_(a) == e(a)).toDouble / ofClass.size).product
    }
    val leaveOneOut = restaurant.examples.indices.map { i =>
      val others = restaurant.examples.patch(i, Nil, 1)
      val e      = restaurant.examples(i)
      val tie    = classes.forall(c => restaurant.attributes.exists(a => others.filter(_(restaurant.target) == c).forall(_(a) != e(a))))
      (maximumLikelihood(others)(e) == e(restaurant.target), tie)
    }
    leaveOneOut.count(_._1) must beEqualTo(7)
    leaveOneOut.zipWithIndex.collect { case ((_, true), i) => i + 1 } must beEqualTo(List(1, 3, 5, 6))
    // the answer fits all 12 training examples with K = 5; the boosting of the library learns each hypothesis on a random
    // resample of the weighted examples, so its training error depends on the draws (1 of 12 here), and is not pinned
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
