package aima.core.learning

import aima.core.learning.DataSet.{errorRate, Hypothesis}

import scala.annotation.tailrec
import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * The hypothesis chosen by [[ModelSelection]], the size it was learned with, and its error rate on the test set.
 *
 * @author Donato Meoli
 */
final case class SelectedModel(hypothesis: Hypothesis, size: Int, errorRate: Double)

/**
  * <pre>
  * function MODEL-SELECTION(Learner, examples, k) returns a (hypothesis, error rate) pair
  *
  *   err &larr; an array, indexed by size, storing validation-set error rates
  *   training_set, test_set &larr; a partition of examples into two sets
  *   for size = 1 to &infin; do
  *     err[size] &larr; CROSS-VALIDATION(Learner, size, training_set, k)
  *     if err is starting to increase significantly then
  *       best_size &larr; the value of size with minimum err[size]
  *       h &larr; Learner(best_size, training_set)
  *       return h, ERROR-RATE(h, test_set)
  *
  * function CROSS-VALIDATION(Learner, size, examples, k) returns error rate
  *
  *   N &larr; the number of examples
  *   errs &larr; 0
  *   for i = 1 to k do
  *     validation_set &larr; examples[(i &minus; 1) &times; N/k:i &times; N/k]
  *     training_set &larr; examples &minus; validation_set
  *     h &larr; Learner(size, training_set)
  *     errs &larr; errs + ERROR-RATE(h, validation_set)
  *   return errs / k   // average error rate on validation sets, across k-fold cross-validation
  * </pre>
  *
  * Figure 18.8 (3rd edition, as CROSS-VALIDATION-WRAPPER; 19.8 in the 4th edition).
  *
  * The examples are shuffled before the partition, and the given fraction of them is the test set. The error
  * "starts to increase significantly" when it exceeds the minimum so far by more than the tolerance; since it may
  * also never increase, the sizes stop at a maximum. Ties between sizes go to the smallest.
  */
object ModelSelection {

  /** A learner of hypotheses whose complexity is set by the size. */
  type Learner = (Int, DataSet) => Hypothesis

  def apply(
      learner: Learner,
      dataSet: DataSet,
      k: Int,
      random: Random,
      testFraction: Double = 0.25,
      tolerance: Double = 0.05,
      maxSize: Int = 10
  ): SelectedModel = {
    val shuffled                = random.shuffle(dataSet.examples)
    val (testSet, trainingSet)  = shuffled.splitAt(math.round(testFraction * shuffled.size).toInt)
    val training                = dataSet.withExamples(trainingSet)

    @tailrec def loop(size: Int, err: Vector[Double]): Vector[Double] = {
      val errs = err :+ crossValidation(learner, size, training, k)
      if (size >= maxSize || errs.last > errs.min + tolerance) errs else loop(size + 1, errs)
    }

    val err      = loop(1, Vector.empty)
    val bestSize = err.indexOf(err.min) + 1
    val h        = learner(bestSize, training)
    SelectedModel(h, bestSize, errorRate(h, testSet, dataSet.target))
  }

  /** The average error rate on the validation sets of k-fold cross-validation. */
  def crossValidation(learner: Learner, size: Int, dataSet: DataSet, k: Int): Double = {
    val examples = dataSet.examples
    val n        = examples.size
    val errs = (1 to k).map { i =>
      val from          = (i - 1) * n / k
      val until         = i * n / k
      val validationSet = examples.slice(from, until)
      val h             = learner(size, dataSet.withExamples(examples.take(from) ++ examples.drop(until)))
      errorRate(h, validationSet, dataSet.target)
    }
    errs.sum / k
  }
}
