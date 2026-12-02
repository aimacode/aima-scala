package aima.core.probability.temporal

import org.specs2.mutable.Specification

import scala.util.Random

/** The edge cases of the temporal models: a certain state, a sensor that rules a state out, a single step or a
  * single particle, ties between the paths, no lag, no observations and no iterations.
  *
  * @author Donato Meoli
  */
class TemporalEdgeCasesSpec extends Specification {
  import HiddenMarkovModel.umbrella

  def close(a: Vector[Double], b: Vector[Double], tolerance: Double = 1e-9): Boolean =
    a.size == b.size && a.zip(b).forall { case (x, y) => math.abs(x - y) <= tolerance }

  // the state never changes and is known to be 0, and a model where the two states cannot be told apart
  val certain: HiddenMarkovModel[Boolean] = HiddenMarkovModel(
    Vector(Vector(1.0, 0.0), Vector(0.0, 1.0)),
    Map(true -> Vector(0.9, 0.2), false -> Vector(0.1, 0.8)),
    Vector(1.0, 0.0)
  )
  val symmetric: HiddenMarkovModel[Boolean] = HiddenMarkovModel(
    Vector(Vector(0.5, 0.5), Vector(0.5, 0.5)),
    Map(true -> Vector(0.5, 0.5), false -> Vector(0.5, 0.5)),
    Vector(0.5, 0.5)
  )

  "Forward-backward" should {
    "keep a certain state certain at every step" in {
      ForwardBackward(List(true, false, true), certain).forall(close(_, Vector(1.0, 0.0))) must beTrue
    }
  }

  "Fixed-lag smoothing with lag 0" should {
    "be filtering" in {
      val (_, estimate) = FixedLagSmoothing(umbrella, 0).step(true)
      estimate.map(close(_, umbrella.forward(umbrella.prior, true))) must beSome(true)
    }
  }

  "Particle filtering" should {
    "keep a single particle in a state of the model" in {
      val samples = ParticleFiltering(true, 1, umbrella, Vector(0), new Random(1L))
      (samples.size must_== 1) and (List(0, 1) must contain(samples.head))
    }
    "move every particle away from a state that the sensor rules out" in {
      val ruledOut = umbrella.copy(sensor = Map(true -> Vector(1.0, 0.0), false -> Vector(0.0, 1.0)))
      val samples  = ParticleFiltering(true, 100, ruledOut, Vector.fill(100)(1), new Random(2L))
      close(ParticleFiltering.estimate(samples, ruledOut), Vector(1.0, 0.0)) must beTrue
    }
  }

  "Viterbi" should {
    "give the filtered most likely state of a single observation" in {
      val (path, messages) = Viterbi(List(true), umbrella)
      (path must_== List(0)) and (messages.head must beCloseTo(0.8182, 1e-4))
    }
    "break ties between the states in favour of the first one" in {
      Viterbi(List(true, false, true), symmetric)._1 must_== List(0, 0, 0)
    }
  }

  "The Kalman filter" should {
    val oneD = KalmanFilter(Vector(Vector(1.0)), Vector(Vector(1.0)), Vector(Vector(1.0)), Vector(Vector(0.0)))
    "give no estimate without observations" in {
      oneD.run(Vector(0.0), Vector(Vector(1.0)), Nil) must beEmpty
    }
    "pin the estimate to the observation of a noiseless sensor" in {
      val (mean, cov) = oneD.filter(Vector(0.0), Vector(Vector(1.0)), Vector(3.0))
      (mean(0) must beCloseTo(3.0, 1e-9)) and (cov(0)(0) must beCloseTo(0.0, 1e-9))
    }
  }

  "A dynamic Bayesian network" should {
    "be the prior slice alone when unrolled for 0 steps, and give the prior without evidence" in {
      (DynamicBayesNet.umbrella.unroll(0).variables.map(_.name) must_== List("Rain_0")) and
        (DynamicBayesNet.umbrella.filter(Nil, "Rain")(true) must beCloseTo(0.5, 1e-9))
    }
    "filter a single step as the hidden Markov model does" in {
      DynamicBayesNet.umbrella.filter(List(Map("Umbrella" -> true)), "Rain")(true) must
        beCloseTo(umbrella.forward(umbrella.prior, true)(0), 1e-9)
    }
  }

  "A hidden Markov model" should {
    "sample the certain run of a model without uncertainty" in {
      val sure = HiddenMarkovModel(Vector(Vector(1.0, 0.0), Vector(0.0, 1.0)), Map("a" -> Vector(1.0, 0.0),
        "b" -> Vector(0.0, 1.0)), Vector(1.0, 0.0))
      sure.sample(3, new Random(3L)) must_== ((List(0, 0, 0), List("a", "a", "a")))
    }
    "fail clearly instead of giving NaN on evidence that no state can produce" in {
      val never = HiddenMarkovModel(umbrella.transition, Map(true -> Vector(0.0, 0.0)), umbrella.prior)
      never.forward(never.prior, true) must throwA[IllegalArgumentException]
    }
    "be its own mixture with weight 1" in {
      HiddenMarkovModel.mixture(List(umbrella), List(1.0)) must_== umbrella
    }
  }

  "Baum-Welch" should {
    "return the model as it is with no iterations or no observations" in {
      (BaumWelch(umbrella, List(true, false), 0) must_== umbrella) and (BaumWelch(umbrella, Nil, 3) must_== umbrella)
    }
    "learn a model of probabilities from a single observation" in {
      val learned = BaumWelch(umbrella, List(true), 1)
      (learned.transition.forall(row => math.abs(row.sum - 1.0) < 1e-9) must beTrue) and
        (learned.prior.sum must beCloseTo(1.0, 1e-9))
    }
  }
}
