package aima.core.learning

import aima.core.learning.DataSet.{errorRate, Hypothesis}

import scala.util.Random

/** The learning curve of a learner on a data set (section 18.3.3 of the 3rd edition; 19.3.3 and figure 19.7 in the
  * 4th edition), after `learning_curve` of aima-python: for each training set size, the mean accuracy on the test
  * set of the hypotheses learned over a number of trials, each trial shuffling the examples, training on the first
  * size of them and testing on the rest.
  *
  * @author Donato Meoli
  */
object LearningCurve {

  def apply(
      learner: DataSet => Hypothesis,
      dataSet: DataSet,
      sizes: List[Int],
      trials: Int,
      random: Random
  ): List[(Int, Double)] = {
    require(sizes.forall(size => size > 0 && size < dataSet.examples.size), "each size must leave a test set")
    sizes.map { size =>
      val accuracies = (1 to trials).map { _ =>
        val (training, test) = random.shuffle(dataSet.examples).splitAt(size)
        1.0 - errorRate(learner(dataSet.withExamples(training)), test, dataSet.target)
      }
      (size, accuracies.sum / trials)
    }
  }
}
