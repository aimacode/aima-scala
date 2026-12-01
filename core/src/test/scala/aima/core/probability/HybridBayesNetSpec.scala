package aima.core.probability

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class HybridBayesNetSpec extends Specification {

  "The linear Gaussian distribution" should {
    "give the densities of aima-python's tests" in {
      (LinearGaussian(Map("h" -> 0.5), 1.0, 0.5).density(Map("h" -> 0.6), 1.0) must
        beCloseTo(0.6664492057835993, 1e-12)) and
        (LinearGaussian(Map("h1" -> 0.5, "h2" -> 1.5), 1.0, 0.5).density(Map("h1" -> 0.6, "h2" -> 0.3), 1.0) must
          beCloseTo(0.2590351913317835, 1e-12))
    }
  }

  "The logit distribution" should {
    "give the probabilities of aima-python's test" in {
      val logit = Logit(0.5, 0.1)
      (logit.probability(Map("h" -> 0.6), value = true) must beCloseTo(0.16857376940725355, 1e-12)) and
        (logit.probability(Map("h" -> 0.6), value = false) must beCloseTo(0.8314262305927465, 1e-12))
    }
    "be 0.5 at the threshold and decrease with the parent" in {
      val logit = Logit(6.0, 1.0)
      (logit.probability(Map("Cost" -> 6.0), value = true) must beCloseTo(0.5, 1e-12)) and
        (logit.probability(Map("Cost" -> 8.0), value = true) must beLessThan(logit.probability(Map("Cost" -> 4.0), value = true)))
    }
  }

  "A hybrid node" should {
    "choose its distribution by the values of its discrete parents" in {
      val subsidy = RandomVariable.boolean("Subsidy")
      val cost = HybridNode[Boolean](
        "Cost",
        List(subsidy),
        List("Harvest"),
        Map(
          List(true)  -> LinearGaussian(Map("Harvest" -> -0.5), 10.0, 1.0),
          List(false) -> LinearGaussian(Map("Harvest" -> -0.5), 12.0, 1.0)
        )
      )
      val withSubsidy    = cost.p(Left(5.0), Map(subsidy -> true), Map("Harvest" -> 10.0))
      val withoutSubsidy = cost.p(Left(5.0), Map(subsidy -> false), Map("Harvest" -> 10.0))
      (withSubsidy must beCloseTo(1.0 / math.sqrt(2.0 * math.Pi), 1e-12)) and (withoutSubsidy must beLessThan(withSubsidy))
    }
  }
}
