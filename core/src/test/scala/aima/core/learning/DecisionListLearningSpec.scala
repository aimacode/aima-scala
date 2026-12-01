package aima.core.learning

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class DecisionListLearningSpec extends Specification {

  val restaurant: DataSet = Restaurant.dataSet

  "A decision list of single literals learned from the restaurant examples" should {
    val list = DecisionListLearning(restaurant, 1)
    "exist and start with Patrons = Some, whose examples all wait" in {
      list.map(_.rules.head) must beSome((Map("Patrons" -> "Some"), "Yes"))
    }
    "classify all the 12 examples correctly" in {
      list.map(l => DataSet.errorRate(l.classify, restaurant.examples, restaurant.target)) must beSome(0.0)
    }
  }

  "Decision-list learning" should {
    "return the trivial decision list No without examples" in {
      DecisionListLearning(restaurant.withExamples(Nil), 1) must beSome(DecisionList(Nil, "No"))
    }
    "fail on two examples with the same attributes and different targets" in {
      val example = Restaurant.examples.head
      val data    = restaurant.withExamples(List(example, example.updated(restaurant.target, "No")))
      DecisionListLearning(data, 3) must beNone
    }
    "learn the conjunction of A and B with tests of 2 literals" in {
      val data = LearningData.conjunction
      DecisionListLearning(data, 2).map(l => DataSet.errorRate(l.classify, data.examples, data.target)) must
        beSome(0.0)
    }
  }
}
