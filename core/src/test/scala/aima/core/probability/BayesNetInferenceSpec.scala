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

  "Elimination-Ask with an order and a trace" should {
    def scopes(steps: List[EliminationAsk.Step[Boolean]]): List[(String, Set[String])] =
      steps.map { case (v, scope) => (v.name, scope.map(_.name)) }

    "sum out Alarm into f(B, E) and then Earthquake into f(B) by default (section 13.3.2)" in {
      val (d, steps) = EliminationAsk.trace(burglary, johnAndMary, burglaryNetwork)
      (d(true) must beCloseTo(0.284 +/- 0.001)) and
        (scopes(steps) must_== List(("Alarm", Set("Burglary", "Earthquake")), ("Earthquake", Set("Burglary"))))
    }
    "make f(A, B) instead when Earthquake is summed out first, with the same answer" in {
      val (d, steps) = EliminationAsk.trace(burglary, johnAndMary, burglaryNetwork, Some(List(earthquake, alarm)))
      (d(true) must beCloseTo(0.284 +/- 0.001)) and
        (EliminationAsk(burglary, johnAndMary, burglaryNetwork, List(earthquake, alarm))(true) must
          beCloseTo(d(true), 1e-12)) and
        (scopes(steps) must_== List(("Earthquake", Set("Alarm", "Burglary")), ("Alarm", Set("Burglary"))))
    }
    "give the prior with no evidence in every order, the calls summed out first leaving factors of Alarm alone" in {
      val noEvidence: Event[Boolean] = Map.empty
      val orders                     = List(earthquake, alarm, johnCalls, maryCalls).permutations.toList
      val all = orders.forall { order =>
        val (d, steps) = EliminationAsk.trace(burglary, noEvidence, burglaryNetwork, Some(order))
        math.abs(d(true) - 0.001) < 1e-12 && steps.map(_._1) == order
      }
      val (_, steps) =
        EliminationAsk.trace(burglary, noEvidence, burglaryNetwork, Some(List(johnCalls, maryCalls, alarm, earthquake)))
      (all must beTrue) and
        (scopes(steps).map(_._2) must_== List(
          Set("Alarm"),
          Set("Alarm"),
          Set("Burglary", "Earthquake"),
          Set("Burglary")
        ))
    }
    "reject an order that does not list each hidden variable once" in {
      EliminationAsk(burglary, Map(johnCalls -> true), burglaryNetwork, List(alarm)) must
        throwA[IllegalArgumentException]
    }
  }

  "The Markov blanket" should {
    "screen the burglary from the calls through the alarm (figure 13.2)" in {
      (burglaryNetwork.markovBlanket(alarm) must_== Set(burglary, earthquake, johnCalls, maryCalls)) and
        (burglaryNetwork.markovBlanket(burglary) must_== Set(earthquake, alarm)) and
        (burglaryNetwork.markovBlanket(johnCalls) must_== Set(alarm))
    }
    "hold Rain, the other parent of WetGrass, for Sprinkler (figure 13.15a)" in {
      sprinklerNetwork.markovBlanket(sprinkler) must_== Set(cloudy, rain, wetGrass)
    }
  }

  "D-separation" should {
    "keep the causes of the alarm independent until it, or a call it makes, is observed (figure 13.2)" in {
      val bn = burglaryNetwork
      (bn.dSeparated(Set(burglary), Set(earthquake)) must beTrue) and
        (bn.dSeparated(Set(burglary), Set(earthquake), Set(alarm)) must beFalse) and
        (bn.dSeparated(Set(burglary), Set(earthquake), Set(maryCalls)) must beFalse) and
        (bn.dSeparated(Set(johnCalls), Set(maryCalls)) must beFalse) and
        (bn.dSeparated(Set(johnCalls), Set(maryCalls), Set(alarm)) must beTrue) and
        (bn.dSeparated(Set(burglary, earthquake), Set(johnCalls, maryCalls), Set(alarm)) must beTrue)
    }
    "follow the common cause Cloudy and the common effect WetGrass of Sprinkler and Rain (figure 13.15a)" in {
      val bn = sprinklerNetwork
      (bn.dSeparated(Set(sprinkler), Set(rain)) must beFalse) and
        (bn.dSeparated(Set(sprinkler), Set(rain), Set(cloudy)) must beTrue) and
        (bn.dSeparated(Set(sprinkler), Set(rain), Set(cloudy, wetGrass)) must beFalse) and
        (bn.dSeparated(Set(cloudy), Set(wetGrass), Set(sprinkler, rain)) must beTrue)
    }
    "imply P(X | y, z) = P(X | z) for all the values of positive probability" in {
      val checks = for {
        bn <- List(burglaryNetwork, sprinklerNetwork)
        pair <- bn.variables.combinations(2).toList
        x = pair.head
        y = pair(1)
        others = bn.variables.filterNot(pair.contains)
        size <- (0 to others.size).toList
        z <- others.combinations(size).toList
        if bn.dSeparated(Set(x), Set(y), z.toSet)
        row <- Factor.assignments(y :: z)
        evidence = (y :: z).zip(row).toMap
        // impossible evidence, e.g., wet grass with no sprinkler and no rain, is left out
        if EnumerationAsk.enumerateAll(bn.nodes, evidence) > 0.0
      } yield math.abs(EnumerationAsk(x, evidence, bn)(true) - EnumerationAsk(x, evidence - y, bn)(true))
      (checks must not(beEmpty)) and (checks.forall(_ < 1e-9) must beTrue)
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

  "the edge cases of inference" should {
    val coin = RandomVariable.boolean("Coin")
    val sure = RandomVariable.boolean("Sure")
    // a single node, and a child that copies it with probability 1
    val single = BayesNet(List(BayesNode.boolean(coin, Nil, Map(List.empty[Boolean] -> 0.3))))
    val copy = BayesNet(
      List(
        BayesNode.boolean(coin, Nil, Map(List.empty[Boolean] -> 0.3)),
        BayesNode.boolean(sure, List(coin), Map(List(true) -> 1.0, List(false) -> 0.0))
      )
    )
    val noEvidence: Event[Boolean] = Map.empty
    "return the prior of a single node without evidence" in {
      EnumerationAsk(coin, noEvidence, single)(true) must beCloseTo(0.3, 1e-12)
      EliminationAsk(coin, noEvidence, single)(true) must beCloseTo(0.3, 1e-12)
    }
    "follow the zero and one probabilities of a deterministic child" in {
      EnumerationAsk(coin, Map(sure -> true), copy)(true) must beCloseTo(1.0, 1e-12)
      EliminationAsk(coin, Map(sure -> false), copy)(true) must beCloseTo(0.0, 1e-12)
      RejectionSampling(coin, Map(sure -> true), copy, 200, new Random(1L))(true) must beCloseTo(1.0, 1e-12)
      LikelihoodWeighting(coin, Map(sure -> true), copy, 200, new Random(2L))(true) must beCloseTo(1.0, 1e-12)
    }
    "draw prior samples that respect a deterministic child" in {
      val random = new Random(3L)
      List.fill(50)(PriorSample(copy, random)).forall(s => s(coin) == s(sure)) must beTrue
    }
  }
}
