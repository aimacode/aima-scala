package aima.core.probability

import aima.core.probability.BayesNetExamples._
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class BayesNetInferenceSpec extends Specification {
  val johnAndMary: Event[Boolean] = Map(johnCalls -> true, maryCalls -> true)

  "Enumeration-Ask" should {
    "give P(Burglary | JohnCalls, MaryCalls) = <0.284, 0.716>" in {
      val d = EnumerationAsk(burglary, johnAndMary, burglaryNetwork)
      (d(true) must beCloseTo(0.284 +/- 0.001)) and (d(false) must beCloseTo(0.716 +/- 0.001))
    }
    "give P(Rain | Sprinkler) = <0.3, 0.7> in the sprinkler network" in {
      EnumerationAsk(rain, Map(sprinkler -> true), sprinklerNetwork)(true) must beCloseTo(0.3 +/- 1e-9)
    }
  }

  "Elimination-Ask" should {
    "give P(Burglary | JohnCalls, MaryCalls) = <0.284, 0.716>" in {
      val d = EliminationAsk(burglary, johnAndMary, burglaryNetwork)
      (d(true) must beCloseTo(0.284 +/- 0.001)) and (d(false) must beCloseTo(0.716 +/- 0.001))
    }
    "agree with enumeration on every query of the sprinkler network" in {
      val e: Event[Boolean] = Map(wetGrass -> true)
      List(cloudy, sprinkler, rain).map { x =>
        EliminationAsk(x, e, sprinklerNetwork)(true) - EnumerationAsk(x, e, sprinklerNetwork)(true)
      }.forall(difference => math.abs(difference) < 1e-12) must beTrue
    }
  }

  "Prior-Sample" should {
    "sample [true, false, true, true] with frequency 0.324 in the sprinkler network" in {
      val random = new Random(1L)
      val target = Map(cloudy -> true, sprinkler -> false, rain -> true, wetGrass -> true)
      val n      = 10000
      val hits   = List.fill(n)(PriorSample(sprinklerNetwork, random)).count(_ == target)
      hits.toDouble / n must beCloseTo(0.324 +/- 0.03)
    }
  }

  "Rejection-Sampling" should {
    "estimate P(Rain | Sprinkler) = <0.3, 0.7>" in {
      val d = RejectionSampling(rain, Map(sprinkler -> true), sprinklerNetwork, 10000, new Random(2L))
      d(true) must beCloseTo(0.3 +/- 0.05)
    }
  }

  "Likelihood-Weighting" should {
    "estimate P(Rain | Sprinkler, WetGrass) = <0.320, 0.680>" in {
      val e: Event[Boolean] = Map(sprinkler -> true, wetGrass -> true)
      val d                 = LikelihoodWeighting(rain, e, sprinklerNetwork, 10000, new Random(3L))
      d(true) must beCloseTo(0.320 +/- 0.03)
    }
  }

  "Gibbs-Ask" should {
    "estimate P(Rain | Sprinkler, WetGrass) = <0.320, 0.680>" in {
      val d = GibbsAsk(rain, Map(sprinkler -> true, wetGrass -> true), sprinklerNetwork, 20000, new Random(4L))
      d(true) must beCloseTo(0.320 +/- 0.05)
    }
    "estimate P(Burglary | JohnCalls, MaryCalls) = <0.284, 0.716>" in {
      val d = GibbsAsk(burglary, johnAndMary, burglaryNetwork, 100000, new Random(5L))
      d(true) must beCloseTo(0.284 +/- 0.04)
    }
  }
}
