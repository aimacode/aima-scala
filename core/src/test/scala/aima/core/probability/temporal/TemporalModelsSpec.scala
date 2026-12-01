package aima.core.probability.temporal

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class TemporalModelsSpec extends Specification {
  import HiddenMarkovModel.umbrella

  def close(a: List[Double], b: List[Double], tolerance: Double): Boolean =
    a.size == b.size && a.zip(b).forall { case (x, y) => math.abs(x - y) <= tolerance }

  "Viterbi" should {
    "find rain, rain, no rain, rain, rain for the umbrella sequence [true, true, false, true, true]" in {
      val (path, messages) = Viterbi(List(true, true, false, true, true), umbrella)
      (path must_== List(0, 0, 1, 0, 0)) and
        (close(messages, List(0.8182, 0.5155, 0.1237, 0.0334, 0.0210), 1e-4) must beTrue)
    }
    "find rain, no rain, no rain, no rain, rain for [true, false, true, false, true]" in {
      val (path, messages) = Viterbi(List(true, false, true, false, true), umbrella)
      (path must_== List(0, 1, 1, 1, 0)) and
        (close(messages, List(0.8182, 0.1964, 0.0275, 0.0154, 0.0042), 1e-4) must beTrue)
    }
    "give nothing for no evidence" in {
      Viterbi(List.empty[Boolean], umbrella) must_== ((Nil, Nil))
    }
  }

  "The Kalman filter" should {
    "give the posterior N(1.875, 0.75) of the one-dimensional random walk after observing 2.5" in {
      val kf                    = KalmanFilter(Vector(Vector(1.0)), Vector(Vector(1.0)), Vector(Vector(2.0)), Vector(Vector(1.0)))
      val estimates             = kf.run(Vector(0.0), Vector(Vector(1.0)), List(Vector(2.5)))
      val (mean, cov)           = estimates.head
      (estimates.size must_== 1) and (mean(0) must beCloseTo(1.875, 1e-9)) and (cov(0)(0) must beCloseTo(0.75, 1e-9))
    }
    "infer a positive velocity from increasing positions in the constant-velocity model" in {
      val kf = KalmanFilter(
        Vector(Vector(1.0, 1.0), Vector(0.0, 1.0)),
        Vector(Vector(1.0, 0.0)),
        Vector(Vector(0.01, 0.0), Vector(0.0, 0.01)),
        Vector(Vector(1.0))
      )
      val estimates = kf.run(Vector(0.0, 0.0), Vector(Vector(1.0, 0.0), Vector(0.0, 1.0)),
        List(1.0, 2.0, 3.0, 4.0, 5.0).map(Vector(_)))
      val (mean, cov) = estimates.last
      (estimates.size must_== 5) and (mean(1) must beGreaterThan(0.0)) and (cov.map(_.size) must_== Vector(2, 2))
    }
    "converge to the steady-state variance (sqrt(5) - 1) / 2 of the unit random walk" in {
      val kf        = KalmanFilter(Vector(Vector(1.0)), Vector(Vector(1.0)), Vector(Vector(1.0)), Vector(Vector(1.0)))
      val estimates = kf.run(Vector(0.0), Vector(Vector(1.0)), List.fill(60)(Vector(0.0)))
      estimates.last._2(0)(0) must beCloseTo((math.sqrt(5.0) - 1.0) / 2.0, 1e-6)
    }
  }

  "The umbrella dynamic Bayesian network" should {
    val dbn = DynamicBayesNet.umbrella

    "unroll to the slices 0, 1 and 2 with the evidence in the slices 1 and 2" in {
      dbn.unroll(2).variables.map(_.name) must_== List("Rain_0", "Rain_1", "Umbrella_1", "Rain_2", "Umbrella_2")
    }
    "filter P(R1 | u1) = 0.818 and P(R2 | u1, u2) = 0.883" in {
      (dbn.filter(List(Map("Umbrella" -> true)), "Rain")(true) must beCloseTo(0.8182, 1e-4)) and
        (dbn.filter(List(Map("Umbrella" -> true), Map("Umbrella" -> true)), "Rain")(true) must beCloseTo(0.8834, 1e-4))
    }
    "agree with the forward algorithm of the hidden Markov model on [true, true, false, true, true]" in {
      val sequence = List(true, true, false, true, true)
      val forward  = sequence.foldLeft(umbrella.prior)(umbrella.forward)
      val belief   = dbn.filter(sequence.map(e => Map("Umbrella" -> e)), "Rain")(true)
      (belief must beCloseTo(forward(0), 1e-9)) and (belief must beCloseTo(0.8673, 1e-4))
    }
  }

  "The hidden Markov model of the umbrella world" should {
    "have two states and the diagonal observation matrix of the umbrella" in {
      (umbrella.numberOfStates must_== 2) and
        (umbrella.observation(true) must_== Vector(Vector(0.9, 0.0), Vector(0.0, 0.2)))
    }
    "filter f(1:1) = <0.818, 0.182> forward from the prior after the umbrella appears" in {
      close(umbrella.forward(umbrella.prior, true).toList, List(0.8182, 0.1818), 1e-4) must beTrue
    }
    "give the backward message b(2:2) = <0.69, 0.41> for the umbrella on day 2" in {
      close(umbrella.backward(Vector(1.0, 1.0), true).toList, List(0.69, 0.41), 1e-9) must beTrue
    }
  }
}
