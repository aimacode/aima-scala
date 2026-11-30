package aima.core.learning

import org.specs2.mutable.Specification

import scala.util.Random

class ModelSelectionSpec extends Specification {

  def treeLearner(random: Random): ModelSelection.Learner =
    (size, dataSet) => DecisionTreeLearning(dataSet, random, maxDepth = size).classify

  "Cross-validation of decision trees on the conjunction of A and B" should {
    val data = LearningData.conjunction
    "find no error with trees of depth 2" in {
      ModelSelection.crossValidation(treeLearner(new Random(1L)), 2, data, 4) must beEqualTo(0.0)
    }
    "find errors with trees of depth 1, which cannot test both A and B" in {
      (ModelSelection.crossValidation(treeLearner(new Random(1L)), 1, data, 4) > 0.1) must beTrue
    }
  }

  "Model selection of decision trees on the conjunction of A and B" should {
    val selected = ModelSelection(treeLearner(new Random(2L)), LearningData.conjunction, 4, new Random(3L))
    "choose depth 2" in {
      selected.size must beEqualTo(2)
    }
    "make no error on the test set" in {
      selected.errorRate must beEqualTo(0.0)
    }
  }
}
