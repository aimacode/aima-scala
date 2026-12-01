package aima.core.learning

import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class DecisionTreeLearningSpec extends Specification {

  val restaurant: DataSet = Restaurant.dataSet

  "The information gain of the restaurant attributes" should {
    "be 1 bit for the entropy of the 6 positive and 6 negative examples" in {
      DecisionTreeLearning.entropy(List(6, 6)) must beCloseTo(1.0, 1e-9)
    }
    "be about 0.541 bits for Patrons and 0 for Type, as in section 19.3.3" in {
      DecisionTreeLearning.importance("Patrons", restaurant.examples, restaurant) must beCloseTo(0.541, 0.001)
      DecisionTreeLearning.importance("Type", restaurant.examples, restaurant) must beCloseTo(0.0, 1e-9)
    }
  }

  "The decision tree learned from the restaurant examples" should {
    val tree = DecisionTreeLearning(restaurant, new Random(1L))

    "test Patrons at the root, as in figure 19.6" in {
      tree must beLike {
        case DecisionFork("Patrons", branches, _) =>
          branches("None") must beEqualTo(DecisionLeaf("No"))
          branches("Some") must beEqualTo(DecisionLeaf("Yes"))
      }
    }
    "test Hungry, then Type, then Fri/Sat for Thai food on the Full branch" in {
      tree must beLike {
        case DecisionFork(_, patrons, _) =>
          patrons("Full") must beLike {
            case DecisionFork("Hungry", hungry, _) =>
              hungry("No") must beEqualTo(DecisionLeaf("No"))
              hungry("Yes") must beLike {
                case DecisionFork("Type", types, _) =>
                  types("Italian") must beEqualTo(DecisionLeaf("No"))
                  types("Burger") must beEqualTo(DecisionLeaf("Yes"))
                  types("Thai") must beLike {
                    case DecisionFork("Fri/Sat", friSat, _) =>
                      friSat must beEqualTo(Map("No" -> DecisionLeaf("No"), "Yes" -> DecisionLeaf("Yes")))
                  }
              }
          }
      }
    }
    "classify all the 12 examples correctly" in {
      DataSet.errorRate(tree.classify, restaurant.examples, restaurant.target) must beEqualTo(0.0)
    }
  }

  "A decision tree of depth at most 1" should {
    "be a stump on Patrons whose Full branch is the plurality value No" in {
      DecisionTreeLearning(restaurant, new Random(1L), maxDepth = 1) must beLike {
        case DecisionFork("Patrons", branches, _) => branches("Full") must beEqualTo(DecisionLeaf("No"))
      }
    }
  }

  "the edge cases of decision tree learning" should {
    val attributes = List("A", "B")
    "learn a leaf from a single example" in {
      val one = DataSet(List(Map("A" -> "1", "B" -> "0", "y" -> "yes")), attributes, "y")
      DecisionTreeLearning(one, new Random(1L)) must beEqualTo(DecisionLeaf("yes"))
    }
    "learn a leaf when all the examples agree" in {
      val same = DataSet(
        List(Map("A" -> "1", "B" -> "0", "y" -> "no"), Map("A" -> "0", "B" -> "1", "y" -> "no")),
        attributes,
        "y"
      )
      DecisionTreeLearning(same, new Random(1L)) must beEqualTo(DecisionLeaf("no"))
    }
    "stop at depth 0 with the plurality value" in {
      val mixed = DataSet(
        List(Map("A" -> "1", "B" -> "0", "y" -> "no"), Map("A" -> "0", "B" -> "1", "y" -> "yes"), Map("A" -> "0", "B" -> "0", "y" -> "yes")),
        attributes,
        "y"
      )
      DecisionTreeLearning(mixed, new Random(1L), maxDepth = 0) must beEqualTo(DecisionLeaf("yes"))
    }
    "have entropy 0 for a single class and 1 bit for two equal classes" in {
      DecisionTreeLearning.entropy(List(5)) must beCloseTo(0.0, 1e-12)
      DecisionTreeLearning.entropy(List(3, 3)) must beCloseTo(1.0, 1e-12)
    }
  }
}
