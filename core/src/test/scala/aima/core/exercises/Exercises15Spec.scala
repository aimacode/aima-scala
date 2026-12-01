package aima.core.exercises

import aima.core.probability.temporal.{
  DynamicBayesNet,
  ForwardBackward,
  HiddenMarkovModel,
  KalmanFilter,
  Matrix,
  SliceNode,
  SliceParent,
  Viterbi
}
import aima.core.probability.{BayesNet, EliminationAsk, EnumerationAsk, Event, RandomVariable}
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises of chapter 15 (Probabilistic Reasoning over Time) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises15Spec extends Specification {
  import Exercises15Spec._

  // 15-Probabilistic-Reasoning-Over-Time/ex_2
  "ch15_ex2: rain grows monotonically to a fixed point with the umbrella every day, and its forecast tends to 0.5" in {
    val hmm      = HiddenMarkovModel.umbrella
    val filtered = Iterator.iterate(hmm.prior)(hmm.forward(_, true)).take(60).map(_(0)).toList
    filtered.zip(filtered.drop(1)).forall { case (p, q) => q >= p } must beTrue
    val fixed = filtered.last
    hmm.forward(Vector(fixed, 1 - fixed), true)(0) must beCloseTo(fixed, 1e-12)
    fixed must beCloseTo(0.8967, 1e-4)
    // forecasting from u1, u2
    val forecast = Iterator.iterate(filtered(2))(p => Matrix.times(hmm.transition.transpose, Vector(p, 1 - p))(0))
      .take(21)
      .toList
    math.abs(forecast.last - 0.5) must beLessThan(1e-6)
    forecast.drop(1).zip(forecast.drop(2)).forall { case (p, q) => math.abs(q - 0.5) <= math.abs(p - 0.5) } must beTrue
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_14
  "ch15_ex14: the variance of the one-dimensional Kalman filter converges to the root of its fixed-point equation" in {
    List((1.0, 1.0), (0.1, 2.0), (4.0, 0.5), (2.0, 0.01)).forall {
      case (sx, sz) =>
        val filter    = KalmanFilter(Vector(Vector(1.0)), Vector(Vector(1.0)), Vector(Vector(sx)), Vector(Vector(sz)))
        val variances = filter.run(Vector(0.0), Vector(Vector(10.0)), List.fill(200)(Vector(1.0))).map(_._2(0)(0))
        val root      = (-sx + math.sqrt(sx * sx + 4 * sx * sz)) / 2
        math.abs(variances.last - root) < 1e-9 && root > 0
    } must beTrue
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_17
  "ch15_ex17: filtering the sleep DBN with enumeration and elimination agree, and smoothing ends at filtering" in {
    val evidence = List(
      Map("RedEyes" -> false, "SleepInClass" -> false),
      Map("RedEyes" -> true, "SleepInClass" -> false),
      Map("RedEyes" -> true, "SleepInClass" -> true)
    )
    def event(steps: Int): Event[Boolean] =
      evidence.take(steps).zipWithIndex.flatMap {
        case (observation, i) => observation.map { case (name, v) => sleep.variable(name, i + 1) -> v }
      }.toMap
    val filtered = (1 to 3).map(t => sleep.filter(evidence.take(t), "EnoughSleep")(true))
    val enumerated =
      (1 to 3).map(t => EnumerationAsk(sleep.variable("EnoughSleep", t), event(t), sleep.unroll(t))(true))
    filtered.zip(enumerated).forall { case (f, e) => math.abs(f - e) < 1e-12 } must beTrue
    val smoothed =
      (1 to 3).map(t => EliminationAsk(sleep.variable("EnoughSleep", t), event(3), sleep.unroll(3))(true))
    smoothed(2) must beCloseTo(filtered(2), 1e-12)
    // the later evidence of red eyes and sleep lowers the probability of enough sleep at t = 1 and 2
    smoothed(0) must beLessThan(filtered(0))
    smoothed(1) must beLessThan(filtered(1))
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_18
  "ch15_ex18: filtering red eyes and sleep in class every day converges to the fixed point of one step" in {
    val tired     = List.fill(12)(Map("RedEyes" -> true, "SleepInClass" -> true))
    val filtered  = (1 to 12).map(t => sleep.filter(tired.take(t), "EnoughSleep")(true))
    def step(p: Double): Double = {
      val enough = 0.8 * p + 0.2 * (1 - p)
      val yes    = 0.2 * 0.1 * enough
      val no     = 0.7 * 0.3 * (1 - enough)
      yes / (yes + no)
    }
    step(filtered.last) must beCloseTo(filtered.last, 1e-9)
    math.abs(filtered(11) - filtered(10)) must beLessThan(1e-9)
    filtered.last must beCloseTo(0.0255, 1e-3)
  }

  import Exercises15Partial._

  // 15-Probabilistic-Reasoning-Over-Time/ex_3
  "ch15_ex3: the divide-and-conquer smoother equals forward-backward and the sum over all sequences" in {
    val random = new Random(153L)
    List(HiddenMarkovModel.umbrella, lopsided).forall { hmm =>
      (0 until 5).forall { trial =>
        val ev       = List.fill(2 + 2 * trial)(random.nextBoolean())
        val smoothed = divideSmooth(hmm, ev.toVector, 0, ev.size, hmm.prior, Vector.fill(2)(1.0))
        val reference = ForwardBackward(ev, hmm)
        val summed   = brute(hmm, ev)
        smoothed.indices.forall { k =>
          smoothed(k).indices.forall(i => math.abs(smoothed(k)(i) - reference(k)(i)) < 1e-12 && math.abs(smoothed(k)(i) - summed(k)(i)) < 1e-12)
        }
      }
    } must beTrue
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_4
  "ch15_ex4: the most likely state at each step can make an impossible sequence, unlike Viterbi" in {
    // A stays in A, B and C go to C, and the start D goes to A, B or C with 0.4, 0.3, 0.3
    val hmm = HiddenMarkovModel(
      Vector(Vector(1.0, 0.0, 0.0, 0.0), Vector(0.0, 0.0, 1.0, 0.0), Vector(0.0, 0.0, 1.0, 0.0), Vector(0.4, 0.3, 0.3, 0.0)),
      Map("y" -> Vector(0.5, 0.5, 0.5, 0.5)),
      Vector(0.0, 0.0, 0.0, 1.0)
    )
    val ev       = List("y", "y")
    val smoothed = ForwardBackward(ev, hmm)
    val flawed   = smoothed.map(v => v.indices.maxBy(v))
    flawed must beEqualTo(List(0, 2))
    sequenceProbability(hmm, flawed, ev) must beEqualTo(0.0)
    val (path, _) = Viterbi(ev, hmm)
    val best      = (for { x <- 0 until 4; y <- 0 until 4 } yield sequenceProbability(hmm, List(x, y), ev)).max
    sequenceProbability(hmm, path, ev) must beGreaterThan(0.0)
    sequenceProbability(hmm, path, ev) must beCloseTo(best, 1e-12)
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_5
  "ch15_ex5: the forward message without normalization sums to the likelihood of the evidence" in {
    val ev  = List(true, true, false, true)
    val hmm = HiddenMarkovModel.umbrella
    val f = ev.foldLeft(hmm.prior) { (m, e) =>
      Matrix.pointwise(hmm.sensor(e), Matrix.times(hmm.transition.transpose, m))
    }
    val likelihood = f.sum
    val dbn        = DynamicBayesNet.umbrella
    val evidence: Event[Boolean] = ev.zipWithIndex.map { case (u, i) => dbn.variable("Umbrella", i + 1) -> u }.toMap
    EnumerationAsk.enumerateAll(dbn.unroll(ev.size).nodes, evidence) must beCloseTo(likelihood, 1e-12)
    val sequences = (0 until 16).map(m => (0 until 4).map(k => (m >> k) & 1).toList)
    sequences.map(xs => sequenceProbability(hmm, xs, ev)).sum must beCloseTo(likelihood, 1e-12)
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_15
  "ch15_ex15: the sleep DBN and its HMM with a single observation of four values filter alike" in {
    sleepFilterAgrees() must beTrue
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_16
  "ch15_ex16: the sleep DBN and its HMM with a single observation of four values filter alike" in {
    sleepFilterAgrees() must beTrue
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_20
  "ch15_ex20: on the umbrella DBN the forward and backward elimination orders keep the factors small" in {
    val sizes = List(3, 4, 5, 6).map { t =>
      val dbn = DynamicBayesNet.umbrella
      val bn  = dbn.unroll(t)
      val e: Event[Boolean] = (1 to t).map(i => dbn.variable("Umbrella", i) -> true).toMap
      val order = (0 until t).toList.map(i => dbn.variable("Rain", i))
      val query = dbn.variable("Rain", t)
      val (pf, sf) = eliminateInOrder(query, e, bn, order)
      val (pb, sb) = eliminateInOrder(query, e, bn, order.reverse)
      (math.abs(pf - pb) < 1e-12 && math.abs(pf - EliminationAsk(query, e, bn)(true)) < 1e-12, sf, sb)
    }
    sizes.forall(_._1) must beTrue
    sizes.forall { case (_, f, b) => f == sizes.head._2 && b == sizes.head._3 && f <= 3 && b <= 3 } must beTrue
  }
}

object Exercises15Spec {

  /** The DBN of the sleeping students of exercise 15.13. */
  val sleep: DynamicBayesNet[Boolean] = DynamicBayesNet(
    List(SliceNode.boolean("EnoughSleep", Nil, Map(List.empty[Boolean] -> 0.6))),
    List(
      SliceNode.boolean(
        "EnoughSleep",
        List(SliceParent("EnoughSleep", previous = true)),
        Map(List(true) -> 0.8, List(false) -> 0.2)
      )
    ),
    List(
      SliceNode.boolean("RedEyes", List(SliceParent("EnoughSleep")), Map(List(true) -> 0.2, List(false) -> 0.7)),
      SliceNode.boolean("SleepInClass", List(SliceParent("EnoughSleep")), Map(List(true) -> 0.1, List(false) -> 0.3))
    )
  )
}

/** Helpers of the exercises of chapter 15. */
object Exercises15Partial {

  /** An HMM whose transitions are not symmetric. */
  val lopsided: HiddenMarkovModel[Boolean] = HiddenMarkovModel(
    Vector(Vector(0.9, 0.1), Vector(0.4, 0.6)),
    Map(true -> Vector(0.75, 0.3), false -> Vector(0.25, 0.7)),
    Vector(0.3, 0.7)
  )

  /** The probability of a sequence of states and of the evidence. */
  def sequenceProbability[E](hmm: HiddenMarkovModel[E], xs: List[Int], ev: List[E]): Double =
    xs.indices.map { k =>
      val step =
        if (k == 0) hmm.prior.indices.map(i => hmm.prior(i) * hmm.transition(i)(xs(0))).sum
        else hmm.transition(xs(k - 1))(xs(k))
      step * hmm.sensor(ev(k))(xs(k))
    }.product

  /** P(X_k | e_1:t) for every k, by summing over all the state sequences. */
  def brute[E](hmm: HiddenMarkovModel[E], ev: List[E]): List[Vector[Double]] = {
    val n = hmm.numberOfStates
    val sequences = ev.indices.foldLeft(List(List.empty[Int]))((acc, _) => for { s <- acc; x <- 0 until n } yield s :+ x)
    val weighted  = sequences.map(xs => (xs, sequenceProbability(hmm, xs, ev)))
    ev.indices.toList.map { k =>
      val sums = Vector.tabulate(n)(x => weighted.collect { case (xs, p) if xs(k) == x => p }.sum)
      sums.map(_ / sums.sum)
    }
  }

  /** The smoother in logarithmic space: the forward message at the start of the range and the backward message at
    * its end, splitting the range in halves.
    */
  def divideSmooth[E](hmm: HiddenMarkovModel[E], ev: Vector[E], lo: Int, hi: Int, f: Vector[Double], b: Vector[Double])
      : List[Vector[Double]] =
    if (hi - lo == 1) List(Matrix.normalize(Matrix.pointwise(hmm.forward(f, ev(lo)), b)))
    else {
      val mid = (lo + hi) / 2
      val fm  = (lo until mid).foldLeft(f)((m, k) => hmm.forward(m, ev(k)))
      val bm  = (mid until hi).reverse.foldLeft(b)((m, k) => hmm.backward(m, ev(k)))
      divideSmooth(hmm, ev, lo, mid, f, bm) ++ divideSmooth(hmm, ev, mid, hi, fm, b)
    }

  /** The sleep DBN as an HMM whose observation is one of the four pairs (red eyes, sleeping in class). */
  def sleepFilterAgrees(): Boolean = {
    val dbn        = Exercises15Spec.sleep
    val (pr, pc)   = (Vector(0.2, 0.7), Vector(0.1, 0.3))
    val sensor = (for { r <- List(true, false); c <- List(true, false) } yield
      (r, c) -> Vector.tabulate(2)(s => (if (r) pr(s) else 1 - pr(s)) * (if (c) pc(s) else 1 - pc(s)))).toMap
    val hmm = HiddenMarkovModel(Vector(Vector(0.8, 0.2), Vector(0.2, 0.8)), sensor, Vector(0.6, 0.4))
    val observations = List((false, false), (true, false), (true, true), (false, true), (true, true))
    val filtered     = observations.scanLeft(hmm.prior)(hmm.forward).tail
    observations.indices.forall { t =>
      val ev = observations.take(t + 1).map { case (r, c) => Map("RedEyes" -> r, "SleepInClass" -> c) }
      math.abs(dbn.filter(ev, "EnoughSleep")(true) - filtered(t)(0)) < 1e-12
    } && (0 to 1).forall(s => math.abs(sensor.values.map(_(s)).sum - 1) < 1e-12)
  }

  /** Variable elimination in the given order: P(X = true | e) and the number of variables of the largest factor. */
  def eliminateInOrder(
      x: RandomVariable[Boolean],
      e: Event[Boolean],
      bn: BayesNet[Boolean],
      order: List[RandomVariable[Boolean]]
  ): (Double, Int) = {
    val (factors, largest) = order.foldLeft((bn.nodes.map(EliminationAsk.makeFactor(_, e)), 0)) {
      case ((fs, size), v) =>
        val joined = fs.filter(_.variables.contains(v)).flatMap(_.variables).distinct.size
        (EliminationAsk.sumOut(v, fs), math.max(size, joined))
    }
    val product = EliminationAsk.pointwiseProduct(factors)
    val (pt, pf) = (product.value(Map(x -> true)), product.value(Map(x -> false)))
    (pt / (pt + pf), largest)
  }
}
