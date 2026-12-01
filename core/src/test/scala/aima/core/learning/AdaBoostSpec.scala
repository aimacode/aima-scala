package aima.core.learning

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class AdaBoostSpec extends Specification {

  val restaurant: DataSet = Restaurant.dataSet

  def trainingError(k: Int): Double =
    DataSet.errorRate(AdaBoost(restaurant, AdaBoost.decisionStump, k), restaurant.examples, restaurant.target)

  "AdaBoost with decision stumps on the restaurant examples" should {
    "with one hypothesis, be the stump on Patrons, wrong on the 2 Full examples that wait" in {
      trainingError(1) must beCloseTo(2.0 / 12, 1e-9)
    }
    "with 10 hypotheses, classify all the 12 examples correctly, which no single stump does" in {
      trainingError(10) must beEqualTo(0.0)
    }
  }

  "The weighted majority" should {
    "follow the hypotheses with the largest total weight" in {
      val yes: DataSet.Hypothesis = _ => "Yes"
      val no: DataSet.Hypothesis  = _ => "No"
      val h                       = AdaBoost.weightedMajority(List((yes, 0.4), (no, 0.3), (no, 0.2)), List("Yes", "No"))
      h(Map.empty) must beEqualTo("No")
    }
  }
}
