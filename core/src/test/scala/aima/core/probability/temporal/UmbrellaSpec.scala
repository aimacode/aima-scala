package aima.core.probability.temporal

import org.specs2.mutable.Specification

import scala.annotation.tailrec
import scala.util.Random

/**
 * @author Donato Meoli
 */
class UmbrellaSpec extends Specification {
  import HiddenMarkovModel.umbrella

  val evidence: List[Boolean] = List(true, true, false, true, true)

  "Forward-Backward" should {
    "smooth P(R1 | u1, u2) = P(R2 | u1, u2) = <0.883, 0.117>" in {
      ForwardBackward(List(true, true), umbrella).map(p => math.round(p(0) * 1000)) must_== List(883L, 883L)
    }
    "smooth the umbrella sequence [true, true, false, true, true]" in {
      val smoothed = ForwardBackward(evidence, umbrella).map(_(0))
      smoothed.zip(List(0.8673, 0.8204, 0.3075, 0.8204, 0.8673)).forall {
        case (p, expected) => math.abs(p - expected) < 1e-4
      } must beTrue
    }
  }

  "The likelihood of the evidence" should {
    "be 1 for no evidence and P(u1) = 0.5 * 0.9 + 0.5 * 0.2 = 0.55 for one umbrella" in {
      (umbrella.likelihood(Nil) must beCloseTo(1.0, 1e-12)) and
        (umbrella.likelihood(List(true)) must beCloseTo(0.55, 1e-12))
    }
    "be P(u1, u2) = 0.3515, from the message <0.45, 0.1>, its prediction <0.345, 0.205> and <0.3105, 0.041>" in {
      umbrella.likelihood(List(true, true)) must beCloseTo(0.3515, 1e-12)
    }
    "sum to 1 over the evidence sequences of each length" in {
      (1 to 4).forall { t =>
        val sequences = List.fill(t)(List(true, false)).foldRight(List(List.empty[Boolean])) { (values, rest) =>
          for {
            e    <- values
            tail <- rest
          } yield e :: tail
        }
        math.abs(sequences.map(umbrella.likelihood).sum - 1.0) < 1e-12
      } must beTrue
    }
    "be the sum over the hidden sequences of the joint probability" in {
      val ev = List(true, true, false, true)
      val joint = List.fill(ev.size + 1)(List(0, 1)).foldRight(List(List.empty[Int])) { (values, rest) =>
        for {
          x    <- values
          tail <- rest
        } yield x :: tail
      }.map { xs =>
        ev.indices.foldLeft(umbrella.prior(xs.head)) { (p, i) =>
          p * umbrella.transition(xs(i))(xs(i + 1)) * umbrella.sensor(ev(i))(xs(i + 1))
        }
      }.sum
      umbrella.likelihood(ev) must beCloseTo(joint, 1e-12)
    }
  }

  "Fixed-Lag-Smoothing" should {
    "give nothing for the first d steps and then P(X(t - d) | e(1:t)) as forward-backward" in {
      val d = 2
      @tailrec def run(
          state: FixedLagSmoothing[Boolean],
          ev: List[Boolean],
          out: List[Option[Vector[Double]]]
      ): List[Option[Vector[Double]]] = ev match {
        case Nil => out.reverse
        case e :: rest =>
          val (next, estimate) = state.step(e)
          run(next, rest, estimate :: out)
      }
      val outputs = run(FixedLagSmoothing(umbrella, d), evidence, Nil)
      val expected = (1 to evidence.size).toList.map { t =>
        if (t > d) Some(ForwardBackward(evidence.take(t), umbrella)(t - d - 1)) else None
      }
      val agree = outputs.zip(expected).forall {
        case (Some(p), Some(q)) => math.abs(p(0) - q(0)) < 1e-9
        case (None, None)       => true
        case _                  => false
      }
      (outputs.take(d) must_== List(None, None)) and (agree must beTrue)
    }
  }

  "Particle-Filtering" should {
    "estimate the filtered P(R2 | u1, u2) = <0.883, 0.117>" in {
      val random  = new Random(6L)
      val n       = 5000
      val initial = ParticleFiltering.initialSamples(n, umbrella, random)
      val samples = List(true, true).foldLeft(initial)((s, e) => ParticleFiltering(e, n, umbrella, s, random))
      ParticleFiltering.estimate(samples, umbrella)(0) must beCloseTo(0.883 +/- 0.05)
    }
  }

  "Matrix.inverse" should {
    "invert the transition matrix of the umbrella world" in {
      val product = Matrix.multiply(umbrella.transition, Matrix.inverse(umbrella.transition))
      product.flatten.zip(Matrix.identity(2).flatten).forall { case (x, y) => math.abs(x - y) < 1e-12 } must beTrue
    }
  }

  "the edge cases of the temporal algorithms" should {
    "smooth and explain no evidence with no distributions and no states" in {
      ForwardBackward(List.empty[Boolean], umbrella) must beEmpty
      Viterbi(List.empty[Boolean], umbrella) must beEqualTo((Nil, Nil))
    }
    "smooth a single observation as the filtered distribution" in {
      ForwardBackward(List(true), umbrella).head(0) must beCloseTo(umbrella.forward(umbrella.prior, true)(0), 1e-12)
    }
  }
}
