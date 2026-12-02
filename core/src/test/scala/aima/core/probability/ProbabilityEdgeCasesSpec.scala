package aima.core.probability

import aima.core.probability.BayesNetExamples._
import org.specs2.mutable.Specification

import scala.util.Random

/** The edge cases of the probability models and of inference in Bayesian networks: evidence on the query variable,
  * which gives the point mass on the observed value (the extension of e with another value of X is contradictory),
  * networks of a single variable, no evidence, and evidence of probability 0, for which NORMALIZE would divide by
  * 0: the book does not define it, and as in aima-python it is a clear failure instead of an estimate of NaN.
  *
  * @author Donato Meoli
  */
class ProbabilityEdgeCasesSpec extends Specification {
  val coin: RandomVariable[Boolean] = RandomVariable.boolean("Coin")
  val sure: RandomVariable[Boolean] = RandomVariable.boolean("Sure")
  val single: BayesNet[Boolean]     = BayesNet(List(BayesNode.boolean(coin, Nil, Map(List.empty[Boolean] -> 0.3))))
  val copy: BayesNet[Boolean] = BayesNet(
    List(
      BayesNode.boolean(coin, Nil, Map(List.empty[Boolean] -> 0.3)),
      BayesNode.boolean(sure, List(coin), Map(List(true) -> 1.0, List(false) -> 0.0))
    )
  )
  val noEvidence: Event[Boolean]  = Map.empty
  val burglaryFalse: Event[Boolean] = Map(burglary -> false, johnCalls -> true)

  "Inference with evidence on the query variable" should {
    "put all the probability on the observed value by enumeration" in {
      val d = EnumerationAsk(burglary, burglaryFalse, burglaryNetwork)
      (d(false) must beCloseTo(1.0, 1e-12)) and (d(true) must beCloseTo(0.0, 1e-12))
    }
    "put all the probability on the observed value by variable elimination" in {
      val d = EliminationAsk(burglary, burglaryFalse, burglaryNetwork)
      (d(false) must beCloseTo(1.0, 1e-12)) and (d(true) must beCloseTo(0.0, 1e-12))
    }
    "put all the probability on the observed value of a single variable" in {
      (EnumerationAsk(coin, Map(coin -> true), single)(true) must beCloseTo(1.0, 1e-12)) and
        (EliminationAsk(coin, Map(coin -> true), single)(true) must beCloseTo(1.0, 1e-12))
    }
    "count only the observed value by rejection sampling" in {
      RejectionSampling(rain, Map(rain -> true), sprinklerNetwork, 500, new Random(1L))(true) must
        beCloseTo(1.0, 1e-12)
    }
    "weight only the observed value by likelihood weighting" in {
      LikelihoodWeighting(rain, Map(rain -> false), sprinklerNetwork, 500, new Random(2L))(false) must
        beCloseTo(1.0, 1e-12)
    }
    "keep the observed value in every state of Gibbs sampling" in {
      (GibbsAsk(rain, Map(rain -> true, sprinkler -> true), sprinklerNetwork, 500, new Random(3L))(true) must
        beCloseTo(1.0, 1e-12)) and
        (GibbsAsk(coin, Map(coin -> false), single, 50, new Random(4L))(false) must beCloseTo(1.0, 1e-12))
    }
  }

  "Inference on a network of a single variable" should {
    "draw prior samples with the frequency of its prior" in {
      val random = new Random(5L)
      val n      = 4000
      List.fill(n)(PriorSample(single, random)).count(_(coin)).toDouble / n must beCloseTo(0.3, 0.03)
    }
    "estimate its prior by rejection sampling and likelihood weighting" in {
      (RejectionSampling(coin, noEvidence, single, 4000, new Random(6L))(true) must beCloseTo(0.3, 0.03)) and
        (LikelihoodWeighting(coin, noEvidence, single, 4000, new Random(7L))(true) must beCloseTo(0.3, 0.03))
    }
    "estimate its prior by Gibbs sampling" in {
      GibbsAsk(coin, noEvidence, single, 4000, new Random(8L))(true) must beCloseTo(0.3, 0.03)
    }
  }

  "Sampling without evidence" should {
    "estimate the prior P(Rain) = 0.5 of the sprinkler network" in {
      (RejectionSampling(rain, noEvidence, sprinklerNetwork, 4000, new Random(9L))(true) must
        beCloseTo(0.5, 0.03)) and
        (LikelihoodWeighting(rain, noEvidence, sprinklerNetwork, 4000, new Random(10L))(true) must
          beCloseTo(0.5, 0.03))
    }
  }

  "Gibbs-Ask with probabilities 0 and 1" should {
    "follow a deterministic child to the certain value of its parent" in {
      GibbsAsk(coin, Map(sure -> true), copy, 200, new Random(11L))(true) must beCloseTo(1.0, 1e-12)
    }
  }

  "Evidence of probability 0" should {
    val never = BayesNet(
      List(
        BayesNode.boolean(coin, Nil, Map(List.empty[Boolean] -> 0.3)),
        BayesNode.boolean(sure, List(coin), Map(List(true) -> 0.0, List(false) -> 0.0))
      )
    )
    "fail clearly instead of giving NaN, since NORMALIZE would divide by 0" in {
      (EnumerationAsk(coin, Map(sure -> true), never) must throwA[IllegalArgumentException]) and
        (EliminationAsk(coin, Map(sure -> true), never) must throwA[IllegalArgumentException]) and
        (EnumerationAsk.jointAsk(List(coin), Map(sure -> true), never) must throwA[IllegalArgumentException])
    }
    "fail clearly when no sample is consistent with the evidence" in {
      (RejectionSampling(coin, Map(sure -> true), never, 100, new Random(12L)) must
        throwA[IllegalArgumentException]) and
        (LikelihoodWeighting(coin, Map(sure -> true), never, 100, new Random(13L)) must
          throwA[IllegalArgumentException])
    }
  }

  val x: RandomVariable[Int] = RandomVariable("X", List(0, 1, 2))
  val y: RandomVariable[Int] = RandomVariable("Y", List(0, 1))
  val pXY: JointDistribution[Int] = JointDistribution(
    List(x, y),
    Map(List(0, 0) -> 0.25, List(0, 1) -> 0.5, List(1, 1) -> 0.125, List(2, 1) -> 0.125)
  )

  "Enumerate-Joint-Ask" should {
    "put all the probability on the observed value of the query variable" in {
      val d = pXY.ask(x, Map(x -> 2, y -> 1))
      (d(2) must beCloseTo(1.0, 1e-12)) and (d(0) must beCloseTo(0.0, 1e-12)) and (d(1) must beCloseTo(0.0, 1e-12))
    }
    "give probabilities 0 and 1 when the evidence determines the query" in {
      val d = pXY.ask(y, Map(x -> 1))
      (d(1) must beCloseTo(1.0, 1e-12)) and (d(0) must beCloseTo(0.0, 1e-12))
    }
    "fail clearly on evidence of probability 0" in {
      val zero = JointDistribution(List(x, y), Map(List(0, 0) -> 0.5, List(0, 1) -> 0.5))
      zero.ask(y, Map(x -> 1)) must throwA[IllegalArgumentException]
    }
    "give the marginal of the query without evidence" in {
      import DentistDomain._
      val d = joint.ask(cavity, Map.empty[RandomVariable[Boolean], Boolean])
      (d(true) must beCloseTo(0.2, 1e-9)) and (d.values.sum must beCloseTo(1.0, 1e-9))
    }
    "normalize the table of a single variable" in {
      val d = JointDistribution(List(y), Map(List(0) -> 0.2, List(1) -> 0.6)).ask(y, Map.empty[RandomVariable[Int], Int])
      (d(0) must beCloseTo(0.25, 1e-12)) and (d(1) must beCloseTo(0.75, 1e-12))
    }
  }

  "A probability distribution" should {
    "fail clearly when the weights sum to 0" in {
      Distribution.normalize(Map("a" -> 0.0, "b" -> 0.0)) must throwA[IllegalArgumentException]
    }
    "give probability 1 to its only value" in {
      Distribution.normalize(Map("a" -> 2.5)) must_== Map("a" -> 1.0)
    }
    "stay empty without values" in {
      Distribution.normalize(Map.empty[String, Double]) must beEmpty
    }
  }

  "A Bayesian network" should {
    "have no variables and give the empty sample when it has no nodes" in {
      val empty = BayesNet[Boolean](Nil)
      (empty.variables must beEmpty) and (PriorSample(empty, new Random(12L)) must beEmpty)
    }
    "reject a variable that is not one of its nodes" in {
      single.node(rain) must throwA[NoSuchElementException]
    }
  }

  val oneVariableBIF: String =
    """network single { }
      |variable A { type discrete [ 2 ] { yes, no }; }
      |probability ( A ) { table 0.3, 0.7; }
      |""".stripMargin

  "Read-BIF" should {
    "read the empty network from an empty text" in {
      ReadBIF("").nodes must beEmpty
    }
    "read a single variable without parents" in {
      val bn = ReadBIF(oneVariableBIF)
      (bn.variables.map(_.name) must_== List("A")) and
        (EnumerationAsk(bn.variables.head, Map.empty[RandomVariable[String], String], bn)("yes") must
          beCloseTo(0.3, 1e-12))
    }
    "reject a probability block of a variable that is not declared" in {
      ReadBIF(oneVariableBIF + "probability ( B | A ) { ( yes ) 0.5, 0.5; ( no ) 0.5, 0.5; }\n") must
        throwA[NoSuchElementException]
    }
  }

  "A hybrid Bayesian network" should {
    "give the Gaussian density of a continuous node without parents" in {
      val node = HybridNode[Boolean]("Cost", Nil, Nil, Map(List.empty[Boolean] -> LinearGaussian(Map.empty, 0.0, 1.0)))
      node.p(Left(0.0), noEvidence, Map.empty) must beCloseTo(1.0 / math.sqrt(2.0 * math.Pi), 1e-12)
    }
    "reject a value of the discrete parent that its table does not have" in {
      val subsidy = RandomVariable.boolean("Subsidy")
      val node =
        HybridNode[Boolean]("Cost", List(subsidy), Nil, Map(List(true) -> LinearGaussian(Map.empty, 1.0, 1.0)))
      node.p(Left(0.0), Map(subsidy -> false), Map.empty) must throwA[NoSuchElementException]
    }
  }
}
