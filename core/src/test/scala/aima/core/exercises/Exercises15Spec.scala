package aima.core.exercises

import aima.core.probability.temporal.{DynamicBayesNet, HiddenMarkovModel, KalmanFilter, Matrix, SliceNode, SliceParent}
import aima.core.probability.{EliminationAsk, EnumerationAsk, Event}
import org.specs2.mutable.Specification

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
