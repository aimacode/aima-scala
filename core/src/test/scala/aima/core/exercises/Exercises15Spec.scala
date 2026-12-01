package aima.core.exercises

import aima.core.probability.temporal.{
  BumpAndTurn,
  DynamicBayesNet,
  ForwardBackward,
  HiddenMarkovModel,
  KalmanFilter,
  Matrix,
  MazeLocalization,
  MazeState,
  RandomWalk,
  SliceNode,
  SliceParent,
  SouthEastBias,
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
    // as in the community answer: the filtered values, the fixed point and the forecasts
    filtered.slice(1, 4).map(p => math.round(p * 1000)) must beEqualTo(List(818L, 883L, 895L))
    math.round(fixed * 10000) must beEqualTo(8967L)
    fixed must beCloseTo((-0.05 + math.sqrt(0.3049)) / 0.56, 1e-9)
    math.round(forecast.head * 10000) must beEqualTo(8834L)
    forecast.slice(1, 9).map(p => math.round(p * 10000)) must
      beEqualTo(List(6533L, 5613L, 5245L, 5098L, 5039L, 5016L, 5006L, 5003L))
    (1 to 20).forall(k => math.abs(forecast(k) - (0.5 + 0.38336 * math.pow(0.4, k.toDouble))) < 1e-5) must beTrue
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
    // as in the community answer: sigma_t^2 from sigma_0^2 = 1 at t = 1, 2, 3, 5, 10, and the limit
    val table = List(
      (1.0, 1.0) -> List(0.667, 0.625, 0.619, 0.618, 0.618, 0.618),
      (4.0, 1.0) -> List(0.833, 0.829, 0.828, 0.828, 0.828, 0.828),
      (1.0, 4.0) -> List(1.333, 1.474, 1.528, 1.557, 1.562, 1.562),
      (0.01, 1.0) -> List(0.502, 0.339, 0.259, 0.181, 0.120, 0.095),
      (1.0, 0.01) -> List(0.00995, 0.00990, 0.00990, 0.00990, 0.00990, 0.00990)
    )
    table.forall {
      case ((sx, sz), row) =>
        val filter    = KalmanFilter(Vector(Vector(1.0)), Vector(Vector(1.0)), Vector(Vector(sx)), Vector(Vector(sz)))
        val variances = filter.run(Vector(0.0), Vector(Vector(1.0)), List.fill(10)(Vector(0.0))).map(_._2(0)(0))
        val fixed     = (-sx + math.sqrt(sx * sx + 4 * sx * sz)) / 2
        val scale     = if (sz < 0.1) 1e5 else 1e3
        List(variances(0), variances(1), variances(2), variances(4), variances(9), fixed).map(v => math.round(v * scale)) ==
          row.map(v => math.round(v * scale))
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
    // as in the community answer
    filtered.zip(List(0.8643, 0.5010, 0.1045)).forall { case (a, b) => math.abs(a - b) < 1e-4 } must beTrue
    smoothed.zip(List(0.7277, 0.2757, 0.1045)).forall { case (a, b) => math.abs(a - b) < 1e-4 } must beTrue
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_18
  "ch15_ex18: filtering red eyes and sleep in class every day converges to the fixed point of one step" in {
    val tired     = List.fill(12)(Map("RedEyes" -> true, "SleepInClass" -> true))
    val filtered  = (1 to 12).map(t => sleep.filter(tired.take(t), "EnoughSleep")(true))
    def step(p: Double): Double = {
      val enough = 0.8 * p + 0.3 * (1 - p)
      val yes    = 0.2 * 0.1 * enough
      val no     = 0.7 * 0.3 * (1 - enough)
      yes / (yes + no)
    }
    step(filtered.last) must beCloseTo(filtered.last, 1e-9)
    math.abs(filtered(11) - filtered(10)) must beLessThan(1e-9)
    // as in the community answer: the filtered values from P(es_0) = 0.7, and the fixed point
    filtered.take(4).map(p => math.round(p * 10000)) must beEqualTo(List(1503L, 541L, 442L, 433L))
    val fixed = Iterator.iterate(0.5)(step).drop(200).next()
    math.round(fixed * 10000) must beEqualTo(432L)
    fixed must beCloseTo((0.143 - math.sqrt(0.018169)) / 0.19, 1e-9)
    filtered.last must beCloseTo(fixed, 1e-6)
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
    // as in the community answer, on its chain of states S, A, B, C, D: from S to A (0.4), staying there, or to B (0.6),
    // which then splits evenly between C and D; the sensor tells nothing
    val chain = HiddenMarkovModel(
      Vector(Vector(0.0, 0.4, 0.6, 0.0, 0.0), Vector(0.0, 1.0, 0.0, 0.0, 0.0), Vector(0.0, 0.0, 0.0, 0.5, 0.5),
        Vector(0.0, 0.0, 0.0, 1.0, 0.0), Vector(0.0, 0.0, 0.0, 0.0, 1.0)),
      Map("y" -> Vector.fill(5)(1.0)),
      Vector(1.0, 0.0, 0.0, 0.0, 0.0)
    )
    val chainSmoothed = ForwardBackward(ev, chain)
    chainSmoothed.map(v => v.indices.maxBy(v)) must beEqualTo(List(2, 1)) // B then A
    chainSmoothed.flatten.zip(List(0.0, 0.4, 0.6, 0.0, 0.0, 0.0, 0.4, 0.0, 0.3, 0.3)).forall { case (a, b) => math.abs(a - b) < 1e-9 } must
      beTrue
    sequenceProbability(chain, List(2, 1), ev) must beEqualTo(0.0)
    val (chainPath, _) = Viterbi(ev, chain)
    chainPath must beEqualTo(List(1, 1))
    sequenceProbability(chain, chainPath, ev) must beCloseTo(0.4, 1e-12)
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
    // as in the community answer: L(u1) = 0.55, L(u1, u2) = 0.3515
    List(List(true), List(true, true)).map { evidence =>
      evidence.foldLeft(hmm.prior)((m, e) => Matrix.pointwise(hmm.sensor(e), Matrix.times(hmm.transition.transpose, m))).sum
    }.zip(List(0.55, 0.3515)).forall { case (a, b) => math.abs(a - b) < 1e-12 } must beTrue
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_15
  "ch15_ex15: the sleep DBN and its HMM with a single observation of four values filter alike" in {
    sleepFilterAgrees(0.7, 0.8, 0.3) must beTrue
    // as in the community answer: symbols (red, class) = TT, TF, FT, FF
    sleepMatrices(0.8, 0.3) must beEqualTo((List(List(0.8, 0.2), List(0.3, 0.7)), List(List(0.02, 0.18, 0.08, 0.72), List(0.21, 0.49, 0.09, 0.21))))
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_16
  "ch15_ex16: the sleep DBN and its HMM with a single observation of four values filter alike" in {
    sleepFilterAgrees(0.6, 0.8, 0.2) must beTrue
    // as in the community answer
    sleepMatrices(0.8, 0.2) must beEqualTo((List(List(0.8, 0.2), List(0.2, 0.8)), List(List(0.02, 0.18, 0.08, 0.72), List(0.21, 0.49, 0.09, 0.21))))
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
    // as in the community answer: P(r3 | u1, u2, u3) = 0.8945, factors of at most 2 variables
    val dbn = DynamicBayesNet.umbrella
    val e3: Event[Boolean] = (1 to 3).map(i => dbn.variable("Umbrella", i) -> true).toMap
    val (p3, size3) = eliminateInOrder(dbn.variable("Rain", 3), e3, dbn.unroll(3), (0 until 3).toList.map(i => dbn.variable("Rain", i)))
    (math.round(p3 * 10000), size3) must beEqualTo((8945L, 2))
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_6
  "ch15_ex6: perfect wall sensing singles out the location in the maze, and small sensor errors keep the answer" in {
    import Exercises15Parity._
    val (cells, exactHmm, trueSymbol) = mazeHmm(0.0)
    val path         = List((1, 1), (1, 2), (1, 3), (2, 3)).map(cells.indexOf(_))
    val observations = path.map(trueSymbol)
    val exact        = observations.foldLeft(exactHmm.prior)(exactHmm.forward)
    exact.count(_ > 0) must beEqualTo(1)
    List(0.01, 0.001).forall { epsilon =>
      val (_, noisyHmm, _) = mazeHmm(epsilon)
      val noisy            = observations.foldLeft(noisyHmm.prior)(noisyHmm.forward)
      noisy.indices.maxBy(noisy) == exact.indices.maxBy(exact)
    } must beTrue
    // as in the community answer: P((2, 3) | e) for epsilon = 0.2, 0.1, 0.01, 0.001
    List(0.2, 0.1, 0.01, 0.001).map { epsilon =>
      val (_, noisyHmm, _) = mazeHmm(epsilon)
      observations.foldLeft(noisyHmm.prior)(noisyHmm.forward)(cells.indexOf((2, 3)))
    }.zip(List(0.7207, 0.8569, 0.9851, 0.9985)).forall { case (a, b) => math.abs(a - b) < 1e-4 } must beTrue
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_7
  "ch15_ex7: a robot biased to the southeast is localized better by its own model than by the random-walk HMM" in {
    import Exercises15Maze._
    // the excess error of the fixed model grows with the bias of the robot it does not know
    excessError(0.9, 0 until 150) must beGreaterThan(excessError(0.0, 0 until 150))
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_8
  "ch15_ex8: with the heading in the state, Viterbi tracks a bump-and-turn robot far better than a random walk" in {
    import Exercises15Maze._
    val (bumpStates, bump) = (maze.states(BumpAndTurn), maze.hmm(0.2, BumpAndTurn))
    val (walkStates, walk) = (maze.states(RandomWalk), maze.hmm(0.2, RandomWalk))
    val errors = (0 until 20).map { seed =>
      val (truth, evidence) = bump.sample(30, new Random(seed.toLong))
      val actual            = truth.map(bumpStates)
      (pathError(Viterbi(evidence, bump)._1.map(bumpStates), actual), pathError(Viterbi(evidence, walk)._1.map(walkStates), actual))
    }
    errors.map(_._1).sum must beLessThan(0.5 * errors.map(_._2).sum)
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_9
  "ch15_ex9: the mixture of the three policies identifies the one the robot follows, and tracks it almost as well" in {
    import Exercises15Maze._
    val policies = List(RandomWalk, SouthEastBias(0.9), BumpAndTurn)
    val models   = policies.map(maze.hmm(0.2, _))
    val observer = HiddenMarkovModel.mixture(models, List.fill(3)(1.0 / 3))
    val block    = HiddenMarkovModel.components(models)
    val runs = policies.indices.toList.map { k =>
      (0 until 20).toList.map { seed =>
        val (truth, evidence) = models(k).sample(40, new Random(seed.toLong))
        val actual            = truth.map(maze.states(policies(k)))
        // the filtered distribution of the mixture, summed over each policy, is its posterior
        val f         = evidence.foldLeft(observer.prior)(observer.forward)
        val posterior = (0 until 3).map(j => f.indices.filter(block(_) == j).map(f).sum)
        val best      = posterior.indices.maxBy(posterior)
        def tracked(j: Int) = pathError(Viterbi(evidence, models(j))._1.map(maze.states(policies(j))), actual)
        (best == k, tracked(k), tracked(best))
      }
    }
    runs.map(_.count(_._1)).forall(_ >= 16) must beTrue
    // tracking with the policy the observer picks costs little more than knowing it
    val all = runs.flatten
    all.map(_._3).sum / all.size must beLessThanOrEqualTo(all.map(_._2).sum / all.size + 0.5)
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_10
  "ch15_ex10: an HMM of position and heading tracks a robot that keeps its heading with probability 0.8" in {
    val runs = (1 to 10).map(i => Exercises15Parity.track(6, 6, 0.8, 40, new Random(1510L + i)))
    // on average within 2 cells, and well below the error of always guessing the center of the grid
    runs.map(_._1).sum / runs.size must beLessThanOrEqualTo(2.0)
    runs.map(_._1).sum must beLessThan(0.75 * runs.map(_._2).sum)
  }

  // 15-Probabilistic-Reasoning-Over-Time/ex_11
  "ch15_ex11: an HMM of position and heading tracks a robot that keeps its heading with probability 0.7" in {
    val runs = (1 to 10).map(i => Exercises15Parity.track(6, 6, 0.7, 40, new Random(1511L + i)))
    runs.map(_._1).sum / runs.size must beLessThanOrEqualTo(2.0)
    runs.map(_._1).sum must beLessThan(0.75 * runs.map(_._2).sum)
  }
}

object Exercises15Spec {

  /** The DBN of the sleeping students: the prior of enough sleep, and its probability after a night with and without
    * enough sleep.
    */
  def sleepDBN(prior: Double, stay: Double, change: Double): DynamicBayesNet[Boolean] = DynamicBayesNet(
    List(SliceNode.boolean("EnoughSleep", Nil, Map(List.empty[Boolean] -> prior))),
    List(
      SliceNode.boolean(
        "EnoughSleep",
        List(SliceParent("EnoughSleep", previous = true)),
        Map(List(true) -> stay, List(false) -> change)
      )
    ),
    List(
      SliceNode.boolean("RedEyes", List(SliceParent("EnoughSleep")), Map(List(true) -> 0.2, List(false) -> 0.7)),
      SliceNode.boolean("SleepInClass", List(SliceParent("EnoughSleep")), Map(List(true) -> 0.1, List(false) -> 0.3))
    )
  )

  /** The DBN of exercise 15.15 (sleep1-exercise), which exercises 15.17 and 15.18 use. */
  val sleep: DynamicBayesNet[Boolean] = sleepDBN(0.7, 0.8, 0.3)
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
  /** The transition matrix and the sensor matrix (states enough and not enough sleep; symbols (red, class) = TT, TF,
    * FT, FF) of the HMM of the sleep DBN, rounded to 12 digits.
    */
  def sleepMatrices(stay: Double, change: Double): (List[List[Double]], List[List[Double]]) = {
    val (pr, pc) = (Vector(0.2, 0.7), Vector(0.1, 0.3))
    def r(x: Double): Double = math.round(x * 1e12) / 1e12
    val symbols = for { red <- List(true, false); cls <- List(true, false) } yield (red, cls)
    (List(List(stay, 1 - stay), List(change, 1 - change)).map(_.map(r)),
      (0 to 1).toList.map(s => symbols.map { case (red, cls) => r((if (red) pr(s) else 1 - pr(s)) * (if (cls) pc(s) else 1 - pc(s))) }))
  }

  def sleepFilterAgrees(prior: Double, stay: Double, change: Double): Boolean = {
    val dbn        = Exercises15Spec.sleepDBN(prior, stay, change)
    val (pr, pc)   = (Vector(0.2, 0.7), Vector(0.1, 0.3))
    val sensor = (for { r <- List(true, false); c <- List(true, false) } yield
      (r, c) -> Vector.tabulate(2)(s => (if (r) pr(s) else 1 - pr(s)) * (if (c) pc(s) else 1 - pc(s)))).toMap
    val hmm =
      HiddenMarkovModel(Vector(Vector(stay, 1 - stay), Vector(change, 1 - change)), sensor, Vector(prior, 1 - prior))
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

/** The maze localization and the tracking of the exercises of chapter 15. */
object Exercises15Parity {

  val maze: Vector[String] = Vector("#######", "#.....#", "#.#.#.#", "#.....#", "#######")

  private val moves = List((-1, 0), (1, 0), (0, -1), (0, 1))

  /** The HMM of the location in the maze, whose sensor reports the walls around with error epsilon on each; also the
    * cells and the symbol of the walls around each cell.
    */
  def mazeHmm(epsilon: Double): (List[(Int, Int)], HiddenMarkovModel[Int], List[Int]) = {
    val cells = for { r <- maze.indices.toList; c <- maze(r).indices.toList if maze(r).charAt(c) == '.' } yield (r, c)
    val n     = cells.size
    val transition = Vector.tabulate(n, n) { (i, j) =>
      val (r, c)    = cells(i)
      val neighbors = moves.map { case (dr, dc) => (r + dr, c + dc) }.filter(cells.contains)
      if (neighbors.contains(cells(j))) 1.0 / neighbors.size else 0.0
    }
    val walls   = cells.map { case (r, c) => moves.map { case (dr, dc) => maze(r + dr).charAt(c + dc) == '#' } }
    val symbols = List.fill(4)(List(true, false)).foldRight(List(List.empty[Boolean]))((vs, acc) => for { v <- vs; r <- acc } yield v :: r)
    val sensor = symbols.indices.map { s =>
      s -> Vector.tabulate(n) { i =>
        val wrong = walls(i).zip(symbols(s)).count { case (a, b) => a != b }
        math.pow(epsilon, wrong.toDouble) * math.pow(1 - epsilon, (4 - wrong).toDouble)
      }
    }.toMap
    (cells, HiddenMarkovModel(transition, sensor, Vector.fill(n)(1.0 / n)), walls.map(symbols.indexOf(_)))
  }

  /** A draw from the distribution. */
  def draw(p: Vector[Double], random: Random): Int = {
    val u = random.nextDouble()
    p.scanLeft(0.0)(_ + _).drop(1).indexWhere(_ > u) match {
      case -1 => p.lastIndexWhere(_ > 0)
      case i  => i
    }
  }

  /** The mean distance between the most likely and the true cell of a robot on an n x m grid that keeps its heading
    * with the given probability (or picks a new one, always at a wall), with a sensor that reports the true cell with
    * probability 0.1, each of the 8 around it with 0.05, each of the 16 around those with 0.025, and nothing
    * otherwise; the first 5 steps are not counted. The second number is the error of always guessing the center.
    */
  def track(n: Int, m: Int, keep: Double, steps: Int, random: Random): (Double, Double) = {
    val headings = Vector((0, 1), (1, 0), (0, -1), (-1, 0))
    val states   = for { x <- (0 until n).toVector; y <- (0 until m).toVector; h <- 0 until 4 } yield (x, y, h)
    val index    = states.zipWithIndex.toMap
    val transition = states.map {
      case (x, y, h) =>
        def inside(d: Int): Boolean = x + headings(d)._1 >= 0 && x + headings(d)._1 < n && y + headings(d)._2 >= 0 && y + headings(d)._2 < m
        val options = (0 until 4).filter(inside)
        val weights =
          if (inside(h)) options.map(d => d -> ((1 - keep) / options.size + (if (d == h) keep else 0.0))).toMap
          else options.map(d => d -> 1.0 / options.size).toMap
        val row = Array.fill(states.size)(0.0)
        weights.foreach { case (d, w) => row(index((x + headings(d)._1, y + headings(d)._2, d))) += w }
        row.toVector
    }
    val cells = for { x <- (0 until n).toVector; y <- (0 until m).toVector } yield (x, y)
    val sensorRows = states.map {
      case (x, y, _) =>
        val near = cells.map { case (cx, cy) => math.max(math.abs(cx - x), math.abs(cy - y)) match {
          case 0 => 0.1
          case 1 => 0.05
          case 2 => 0.025
          case _ => 0.0
        } }
        near :+ (1 - near.sum)
    }
    val sensor = (0 to cells.size).map(o => o -> sensorRows.map(_(o))).toMap
    val hmm    = HiddenMarkovModel(transition, sensor, Vector.fill(states.size)(1.0 / states.size))
    val (truth, observations) = (1 to steps).foldLeft((List.empty[Int], List.empty[Int], random.nextInt(states.size))) {
      case ((ts, os, state), _) =>
        val next = draw(transition(state), random)
        (ts :+ next, os :+ draw(sensorRows(next), random), next)
    } match { case (ts, os, _) => (ts, os) }
    val filtered = observations.scanLeft(hmm.prior)(hmm.forward).tail
    val errors = filtered.zip(truth).map {
      case (f, t) =>
        val location = cells.map { case (cx, cy) => (0 until 4).map(h => f(index((cx, cy, h)))).sum }
        val (mx, my) = cells(location.indices.maxBy(location))
        math.abs(mx - states(t)._1) + math.abs(my - states(t)._2)
    }
    val center    = ((n - 1) / 2.0, (m - 1) / 2.0)
    val baseline  = truth.map(t => math.abs(states(t)._1 - center._1) + math.abs(states(t)._2 - center._2))
    (errors.drop(5).sum.toDouble / errors.drop(5).size, baseline.drop(5).sum / baseline.drop(5).size)
  }
}

/** The maze localization of exercises 15.7 to 15.9. */
object Exercises15Maze {

  val maze: MazeLocalization = MazeLocalization(
    Vector(
      "##################",
      "#....#.....##....#",
      "#.##...#.#....#..#",
      "#..#.#...#.##...##",
      "#....#.#......#..#",
      "##################"
    )
  )

  /** The mean Manhattan distance between the squares of two state sequences. */
  def pathError(path: List[MazeState], truth: List[MazeState]): Double =
    path.zip(truth).map { case (a, b) => math.abs(a.cell._1 - b.cell._1) + math.abs(a.cell._2 - b.cell._2) }.sum.toDouble /
      truth.size

  /** The mean error of the most likely square of the filtered distribution. */
  def localizationError(model: HiddenMarkovModel[List[Boolean]], truth: List[MazeState], evidence: List[List[Boolean]]): Double = {
    val states = maze.states(RandomWalk)
    val guesses = evidence.scanLeft(model.prior)(model.forward).tail.map(f => states(f.indices.maxBy(f)))
    pathError(guesses, truth)
  }

  /** The mean localization error of the random-walk HMM with uniform prior minus that of the true model, for a robot
    * that starts in the northwest of the maze and moves southeast with the given bias.
    */
  def excessError(bias: Double, seeds: Range): Double = {
    val fixed     = maze.hmm(0.2, RandomWalk)
    val robot     = maze.hmm(0.2, SouthEastBias(bias))
    val states    = maze.states(RandomWalk)
    val northwest = states.map(s => if (s.cell._1 <= 2 && s.cell._2 <= 8) 1.0 else 0.0)
    val trueModel = robot.copy(prior = northwest.map(_ / northwest.sum))
    seeds.map { seed =>
      val (truth, evidence) = robot.sample(30, new Random(seed.toLong), northwest)
      val actual            = truth.map(states)
      localizationError(fixed, actual, evidence) - localizationError(trueModel, actual, evidence)
    }.sum / seeds.size
  }
}
