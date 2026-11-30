package aima.core.learning

import org.specs2.mutable.Specification

import scala.util.Random

class SyntheticDataSpec extends Specification {

  "The waiting decision tree of figure 19.3" should {
    "agree with the restaurant examples but x4" in {
      Restaurant.examples.map(e => SyntheticData.waitingDecisionTree.classify(e) == e(Restaurant.target)) must_==
        List(true, true, true, false, true, true, true, true, true, true, true, true)
    }
  }

  "The synthetic data sets" should {
    "label the synthetic restaurant examples by the waiting decision tree, which a learned tree fits" in {
      val data = SyntheticData.syntheticRestaurant(100, new Random(1L))
      val tree = DecisionTreeLearning(data, new Random(2L))
      (data.examples.forall(e => e(Restaurant.target) == SyntheticData.waitingDecisionTree.classify(e)) must beTrue) and
        (DataSet.errorRate(tree.classify, data.examples, data.target) must_== 0.0)
    }
    "label the majority, parity and xor problems" in {
      val random = new Random(3L)
      def bitsOf(e: DataSet.Example, k: Int): List[Int] = (1 to k).toList.map(i => e(i.toString).toInt)
      val majority = SyntheticData.majority(5, 50, random)
      val parity   = SyntheticData.parity(4, 50, random)
      val xor      = SyntheticData.xor(20, random)
      (majority.examples.forall(e => (e("Target") == "1") == (bitsOf(e, 5).sum >= 3)) must beTrue) and
        (parity.examples.forall(e => e("Target").toInt == bitsOf(e, 4).sum % 2) must beTrue) and
        (xor.examples.forall(e => (e("Target") == "1") == (e("1") != e("2"))) must beTrue) and
        (majority.examples must haveSize(50))
    }
  }
}
