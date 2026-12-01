package aima.core.learning

import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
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

  "The learning curve of decision trees on the conjunction of A and B" should {
    val data = LearningData.conjunction
    "give accuracy 1 at every size to a learner that knows the target" in {
      val oracle: DataSet => DataSet.Hypothesis =
        _ => (e: DataSet.Example) => if (e("A") == "1" && e("B") == "1") "Yes" else "No"
      LearningCurve(oracle, data, List(2, 16, 30), 5, new Random(4L)) must_== List((2, 1.0), (16, 1.0), (30, 1.0))
    }
    "rise from the accuracy of a single example to that of the whole concept" in {
      val tree: DataSet => DataSet.Hypothesis = dataSet => DecisionTreeLearning(dataSet, new Random(5L)).classify
      val curve                               = LearningCurve(tree, data, List(1, 30), 20, new Random(6L))
      (curve.map(_._1) must_== List(1, 30)) and (curve(0)._2 < curve(1)._2 must beTrue) and
        (curve(1)._2 must beGreaterThanOrEqualTo(0.9))
    }
  }
}
