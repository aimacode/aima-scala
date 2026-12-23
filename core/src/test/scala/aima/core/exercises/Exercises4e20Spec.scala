package aima.core.exercises

import aima.core.exercises.Exercises4e12Spec.{boolNet, cpt0, cpt1, ev, v}
import aima.core.learning.{DataSet, NaiveBayes}
import aima.core.nlp.CountingProbDist
import aima.core.probability.{BayesNet, EnumerationAsk}
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises new in the 4th edition, chapter 20 (Learning Probabilistic Models), of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises4e20Spec extends Specification {
  import Exercises4e20Spec._

  // 4e/20/MISC.A
  "ch4e20_ex1: what doubling the features does to naive Bayes" in {
    val random = new Random(1L)
    val k      = 2
    def example(): List[String] = {
      val y = if (random.nextDouble() < 0.7) 1 else -1
      (List.fill(k)(if (random.nextDouble() < 0.65) y else -y) :+ y).map(_.toString)
    }
    def doubled(e: List[String]): List[String] = (e.take(k) ++ e.take(k)) :+ e.last
    def accuracy(train: List[List[String]], test: List[List[String]], doubling: Boolean): Int = {
      val (tr, te) = if (doubling) (train.map(doubled), test.map(doubled)) else (train, test)
      val n        = tr.head.size - 1
      val names    = (0 until n).toList.map(i => s"f$i")
      def toExample(e: List[String]): Map[String, String] = (names.zip(e.init) :+ ("y" -> e.last)).toMap
      val dataSet = DataSet(tr.map(toExample), names, "y", (names :+ "y").map(a => (a, classes)).toMap)
      val h       = NaiveBayes.discrete(dataSet, 1, classes)
      te.count(e => h(toExample(e) - "y") == e.last)
    }
    val verdicts = (1 to 200).foldLeft(Map("i" -> false, "ii" -> false, "iv" -> false, "v" -> false, "vi" -> true)) {
      (verdicts, _) =>
        val train            = List.fill(12)(example())
        val test             = List.fill(30)(example())
        val (original, twice) = (accuracy(train, test, doubling = false), accuracy(train, test, doubling = true))
        train.foldLeft(verdicts.updated("i", verdicts("i") || original > twice).updated("ii", verdicts("ii") || twice > original)) {
          (found, e) =>
            val p = naiveBayesPosterior(train, e.take(k), 1)
            val q = naiveBayesPosterior(train.map(doubled), e.take(k) ++ e.take(k), 1)
            found
              .updated("iv", found("iv") || math.abs(p - 0.5) > math.abs(q - 0.5) + 1e-9)
              .updated("v", found("v") || math.abs(q - 0.5) > math.abs(p - 0.5) + 1e-9)
              .updated("vi", found("vi") && close(p, q))
        }
    }
    // (i), (v) true and (vi) false, as in the authors' answer; (iii) is false since (i) is true. But (ii) and (iv)
    // are true as well, while the authors' answer says false: doubling the features doubles their log-likelihood
    // ratio and not the log prior odds, so when the prior and the features disagree the doubled features can turn a
    // wrong prediction of the prior into a right one, and the posterior of the original features, nearer to the
    // prior, can be the more extreme
    verdicts must_== Map("i" -> true, "ii" -> true, "iv" -> true, "v" -> true, "vi" -> false)
  }

  // 4e/20/MISC.F
  "ch4e20_ex2: the estimate of P(F1 | Y = 0) is the frequency among the examples with Y = 0" in {
    val f1   = List(0, 0, 1, 0, 1, 1, 1, 1)
    val y    = List(0, 0, 0, 1, 1, 0, 0, 1)
    val dist = CountingProbDist.from(f1.zip(y).collect { case (f, 0) => f })
    close(dist(1), f1.zip(y).count(_ == ((1, 0))).toDouble / y.count(_ == 0)) must beTrue
    close(dist(0) + dist(1), 1.0) must beTrue
  }

  // 4e/20/NBSP
  "ch4e20_ex3: the parameters and the maximum-likelihood estimates of the spam model" in {
    val (hours, words, senders) = ((1 to 24).toList, List("yes", "no"), List("K", "S", "U"))
    val examples                = List(List("3", "yes", "S", "spam"), List("14", "no", "K", "ham"), List("15", "no", "K", "ham"))
    // (a) the free parameters: 1 for the class, (24 - 1) * 2, (2 - 1) * 2 and (3 - 1) * 2
    1 + (hours.size - 1) * 2 + (words.size - 1) * 2 + (senders.size - 1) * 2 must_== 53
    // (b) the maximum-likelihood estimates, as in the authors' answer
    val prior = CountingProbDist.from(examples.map(_.last))
    close(prior("spam"), 1.0 / 3) must beTrue
    def given(c: String, i: Int): CountingProbDist[String] = CountingProbDist.from(examples.filter(_.last == c).map(_(i)))
    (close(given("spam", 0)("3"), 1.0) && close(given("ham", 0)("14"), 0.5)) must beTrue
    (close(given("ham", 0)("15"), 0.5) && close(given("spam", 1)("yes"), 1.0)) must beTrue
    (close(given("spam", 2)("S"), 1.0) && close(given("ham", 2)("K"), 1.0)) must beTrue
    // (c) both classes give (H = 3, W = no, E = U) the likelihood 0
    val x = List("3", "no", "U")
    List("spam", "ham").forall(c => prior(c) * x.indices.map(i => given(c, i)(x(i))).product == 0.0) must beTrue
  }

  // 4e/20/STOP
  "ch4e20_ex4: the naive Bayes net of the stop lights, and the full model it misses" in {
    val stop = List.fill(3)(List("g", "r", "w")) ++ List.fill(3)(List("r", "g", "w")) :+ List("r", "r", "b")
    def frequency(event: List[String] => Boolean, condition: List[String] => Boolean = _ => true): Double = {
      val chosen = stop.filter(condition)
      chosen.count(event).toDouble / chosen.size
    }
    val pw = frequency(_(2) == "w")
    val s1 = List("w", "b").map(w => (w, frequency(_.head == "r", _(2) == w))).toMap
    val s2 = List("w", "b").map(w => (w, frequency(_(1) == "r", _(2) == w))).toMap
    // (a) the counts are those of the naive Bayes learner
    val names   = List("S1", "S2")
    val dataSet = DataSet(stop.map(d => Map("S1" -> d.head, "S2" -> d(1), "W" -> d(2))), names, "W",
      Map("S1" -> List("g", "r"), "S2" -> List("g", "r"), "W" -> List("w", "b")))
    NaiveBayes.discrete(dataSet, 0)(Map("S1" -> "g", "S2" -> "r")) must_== "w"
    // (b) the posterior of the naive Bayes net, by enumeration, is Bayes' rule on the counts
    val net = boolNet(List(("W", Nil, cpt0(pw)), ("S1", List("W"), cpt1(s1("w"), s1("b"))),
      ("S2", List("W"), cpt1(s2("w"), s2("b")))))
    val broken = EnumerationAsk(v("W"), ev("S1" -> true, "S2" -> true), net)(false)
    val bayes  = (1 - pw) * s1("b") * s2("b") / ((1 - pw) * s1("b") * s2("b") + pw * s1("w") * s2("w"))
    close(broken, bayes) must beTrue
    // (c) the full model gives the frequency among the days with both lights red, which differs from the naive Bayes
    // posterior: the lights are not independent given W
    close(frequency(_(2) == "b", _.take(2) == List("r", "r")), broken) must beFalse
  }

  // 4e/20/BOWS
  "ch4e20_ex6: the threshold of the prior, and the word frequencies of the bag of words" in {
    val spam = Map("note" -> 1.0 / 6, "to" -> 1.0 / 8, "self" -> 1.0 / 4, "become" -> 1.0 / 4, "perfect" -> 1.0 / 8)
    val ham  = Map("note" -> 1.0 / 8, "to" -> 1.0 / 3, "self" -> 1.0 / 4, "become" -> 1.0 / 12, "perfect" -> 1.0 / 12)
    def label(prior: Double, email: List[String]): String =
      if (prior * email.map(spam).product > (1 - prior) * email.map(ham).product) "spam" else "ham"
    // (a) the threshold, by bisection, is where the two scores are equal
    val (_, high) = (1 to 60).foldLeft((0.0, 1.0)) {
      case ((low, high), _) =>
        val middle = (low + high) / 2
        if (label(middle, List("perfect", "note")) == "spam") (low, middle) else (middle, high)
    }
    close(high * spam("perfect") * spam("note"), (1 - high) * ham("perfect") * ham("note"), 1e-12) must beTrue
    // (b) the word estimates of CountingProbDist are the word frequencies in each class
    val training = List(("dear sir i write to you in hope of recovering my gold watch", "spam"),
      ("hey lunch at 12", "ham"), ("fine watch it tomorrow night", "ham"))
    def tokens(c: String): List[String] = training.collect { case (text, d) if d == c => text.split(" ").toList }.flatten
    val words = List("spam", "ham").map(c => (c, CountingProbDist.from(tokens(c)))).toMap
    List("spam", "ham").forall { c =>
      tokens(c).toSet.forall(w => close(words(c)(w), tokens(c).count(_ == w).toDouble / tokens(c).size))
    } must beTrue
    words("ham")("gauntlet") must_== 0.0
    val classes = CountingProbDist.from(training.map(_._2))
    close(classes("ham") + classes("spam"), 1.0) must beTrue
  }

  // 4e/20/HNBM
  "ch4e20_ex8: the counts maximize the likelihood of the hierarchical naive Bayes model" in {
    val rows = List(
      "X11" -> List(0, 1, 1, 0, 1, 0, 1, 1, 1, 0),
      "X21" -> List(0, 0, 0, 1, 1, 1, 0, 1, 0, 0),
      "X12" -> List(0, 0, 0, 0, 0, 0, 1, 0, 0, 0),
      "X22" -> List(0, 0, 0, 0, 0, 1, 0, 0, 0, 0),
      "Y1"  -> List(0, 0, 0, 0, 1, 1, 1, 1, 1, 0),
      "Y2"  -> List(0, 0, 0, 1, 1, 1, 1, 1, 0, 0),
      "Z"   -> List(0, 0, 0, 0, 1, 1, 1, 1, 0, 0)
    )
    val samples = rows.map(_._2).transpose.map(column => rows.map(_._1).zip(column).toMap)
    def likelihood(params: List[Double]): Double = {
      val net = hierarchical(params)
      (for {
        s    <- samples
        name <- rows.map(_._1)
      } yield {
        val event = s.map { case (x, value) => (v(x), value == 1) }
        math.log(math.max(net.node(v(name)).p(s(name) == 1, event), 1e-300))
      }).sum
    }
    // (a) the counts maximize the likelihood: no move on a grid around them does better
    def matches(x: String, y: String): Int = samples.count(s => s(x) == s(y))
    val size = samples.size.toDouble
    val p1   = (matches("X11", "Y1") + matches("X12", "Y2")) / (2 * size)
    val p2   = (matches("X21", "Y1") + matches("X22", "Y2")) / (2 * size)
    val r    = samples.count(_("Z") == 1) / size
    def q(z: Int): Double =
      samples.filter(_("Z") == z).map(s => s("Y1") + s("Y2")).sum.toDouble / (2 * samples.count(_("Z") == z))
    val best = List(p1, p2, q(0), q(1), r)
    val top  = likelihood(best)
    (for {
      i    <- best.indices.toList
      step <- List(-0.02, 0.02)
    } yield likelihood(best.updated(i, math.min(math.max(best(i) + step, 1e-6), 1 - 1e-6))) <= top + 1e-9)
      .forall(identity) must beTrue
    // (b) the posterior of Y2 depends on p1 and p2 through the evidence on X^2
    val e = ev("X12" -> true, "X22" -> true, "Y1" -> true)
    List((0.6, 0.8), (0.6, 0.9), (0.7, 0.7))
      .map { case (a, b) => math.round(EnumerationAsk(v("Y2"), e, hierarchical(List(a, b, 0.3, 0.9, 0.4)))(true) * 1e9) }
      .distinct
      .size must_== 3
  }

  // 4e/20/NBLP
  "ch4e20_ex11: the estimates of the naive Bayes models with one and with two parameters" in {
    val random = new Random(11L)
    val keys = for {
      x1 <- List(0, 1)
      x2 <- List(0, 1)
      y  <- List(0, 1)
    } yield (x1, x2, y)
    List.fill(20) {
      val n     = keys.map(key => (key, random.nextInt(10))).toMap
      val total = n.values.sum.toDouble
      def logLikelihood(lambda: Double, p1: Double, p2: Double): Double =
        n.map {
          case ((x1, x2, y), c) =>
            val py = if (y == 0) lambda else 1 - lambda
            c * (math.log(py) + math.log(if (x1 == y) p1 else 1 - p1) + math.log(if (x2 == y) p2 else 1 - p2))
        }.sum
      // the counting estimates of M2, where each feature has its own parameter
      val lambda = n.collect { case ((_, _, 0), c) => c }.sum / total
      val p1     = n.collect { case ((x1, _, y), c) if x1 == y => c }.sum / total
      val p2     = n.collect { case ((_, x2, y), c) if x2 == y => c }.sum / total
      if (!(0 < lambda && lambda < 1 && 0 < p1 && p1 < 1 && 0 < p2 && p2 < 1)) true
      else {
        val top  = logLikelihood(lambda, p1, p2)
        val grid = (1 until 200).map(_ / 200.0)
        // they maximize the likelihood of M2, one parameter at a time
        val m2 = grid.forall { q =>
          List(logLikelihood(q, p1, p2), logLikelihood(lambda, q, p2), logLikelihood(lambda, p1, q)).max <= top + 1e-9
        }
        // (c) and its likelihood is at least that of M1, the case p1 = p2, at every p
        m2 && grid.forall(q => logLikelihood(lambda, q, q) <= top + 1e-9)
      }
    }.forall(identity) must beTrue
    // (b) the class of largest joint probability is the sign of the log odds of naive Bayes
    def classify(lambda: Double, p: Double, x1: Int, x2: Int): Int =
      List(0, 1).maxBy { y =>
        (if (y == 0) lambda else 1 - lambda) * (if (x1 == y) p else 1 - p) * (if (x2 == y) p else 1 - p)
      }
    // log P(Y = 0 | x1, x2) - log P(Y = 1 | x1, x2)
    def logOdds(lambda: Double, p: Double, x1: Int, x2: Int): Double =
      math.log(lambda / (1 - lambda)) + List(x1, x2).map(x => (if (x == 0) 1 else -1) * math.log(p / (1 - p))).sum
    (for {
      (lambda, p) <- List((3.0 / 4, 5.0 / 8), (3.0 / 5, 3.0 / 7))
      x1          <- List(0, 1)
      x2          <- List(0, 1)
    } yield classify(lambda, p, x1, x2) == (if (logOdds(lambda, p, x1, x2) >= 0) 0 else 1)).forall(identity) must beTrue
  }
}

object Exercises4e20Spec {

  val classes: List[String] = List("1", "-1")

  def close(x: Double, y: Double, tolerance: Double = 1e-9): Boolean = math.abs(x - y) <= tolerance

  /** P(Y = 1 | x) of the naive Bayes model counted on examples (features first, class last), as NaiveBayes.discrete
    * counts it.
    */
  def naiveBayesPosterior(examples: List[List[String]], x: List[String], smoothing: Int): Double = {
    val empty = classes.foldLeft(CountingProbDist.empty[String](smoothing))(_ smoothFor _)
    val prior = empty.addAll(examples.map(_.last))
    val dists = for {
      c <- classes
      i <- x.indices
    } yield ((c, i), empty.addAll(examples.filter(_.last == c).map(_(i))))
    val table = dists.toMap
    val score = classes.map(c => (c, prior(c) * x.indices.map(i => table((c, i))(x(i))).product)).toMap
    score(classes.head) / score.values.sum
  }

  /** The hierarchical naive Bayes model of the figure, with the parameters p1, p2, q0, q1, r. */
  def hierarchical(params: List[Double]): BayesNet[Boolean] = {
    val (p1, p2, q0, q1, r) = (params(0), params(1), params(2), params(3), params(4))
    boolNet(List(("Z", Nil, cpt0(r)), ("Y1", List("Z"), cpt1(q1, q0)), ("Y2", List("Z"), cpt1(q1, q0)),
      ("X11", List("Y1"), cpt1(p1, 1 - p1)), ("X21", List("Y1"), cpt1(p2, 1 - p2)),
      ("X12", List("Y2"), cpt1(p1, 1 - p1)), ("X22", List("Y2"), cpt1(p2, 1 - p2))))
  }
}
