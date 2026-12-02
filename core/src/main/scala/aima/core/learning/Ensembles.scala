package aima.core.learning

import aima.core.learning.DataSet.{Example, Hypothesis}

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/** The plurality learner and the ensembles of section 18.10 (3rd edition; 19.8 in the 4th edition), after
  * `PluralityLearner`, `EnsembleLearner`, `weighted_mode`, `weighted_replicate`, `WeightedLearner` and
  * `RandomForest` of aima-python.
  *
  * @author Donato Meoli
  */
object Ensembles {

  /** The most common value of the list, the first one to appear on ties. */
  def mode[T](values: List[T]): T = {
    val counts = values.groupMapReduce(identity)(_ => 1)(_ + _)
    values.maxBy(counts)
  }

  /** The value with the greatest total weight, the first one to appear on ties. */
  def weightedMode[T](values: List[T], weights: List[Double]): T = {
    val totals = values.zip(weights).groupMapReduce(_._1)(_._2)(_ + _)
    values.maxBy(totals)
  }

  /** The hypothesis that always predicts the most common target value of the data set, the baseline of the
    * learners.
    */
  def pluralityLearner(dataSet: DataSet): Hypothesis = {
    val value = mode(dataSet.examples.flatMap(_.get(dataSet.target)))
    _ => value
  }

  /** The hypothesis of the majority vote of the hypotheses that the learners learn from the data set. */
  def ensembleLearner(learners: List[DataSet => Hypothesis]): DataSet => Hypothesis = { dataSet =>
    val hypotheses = learners.map(_(dataSet))
    example => mode(hypotheses.map(_(example)))
  }

  /** n elements of the sequence, each repeated in proportion to its weight: the integer parts of the normalized
    * weights times n are deterministic, and the rest is sampled with probability proportional to the fractions.
    */
  def weightedReplicate[T](seq: List[T], weights: List[Double], n: Int, random: Random): List[T] = {
    val total     = weights.sum
    val scaled    = weights.map(_ / total * n)
    val wholes    = scaled.map(w => math.floor(w + 1e-9).toInt)
    val fractions = scaled.zip(wholes).map { case (w, k) => math.max(0.0, w - k) }
    val fixed     = seq.zip(wholes).flatMap { case (x, k) => List.fill(k)(x) }
    fixed ++ weightedSampleWithReplacement(n - wholes.sum, seq, fractions, random)
  }

  /** n elements drawn with replacement, each with probability proportional to its weight. */
  def weightedSampleWithReplacement[T](n: Int, seq: List[T], weights: List[Double], random: Random): List[T] = {
    val cumulative = weights.scanLeft(0.0)(_ + _).tail.toVector
    val elements   = seq.toVector
    List.fill(n) {
      val r = random.nextDouble() * cumulative.last
      val i = cumulative.indexWhere(_ > r)
      elements(if (i < 0) elements.size - 1 else i)
    }
  }

  /** A learner of weighted examples from one of unweighted examples: it learns from a data set of as many examples,
    * each replicated in proportion to its weight.
    */
  def weightedLearner(learner: DataSet => Hypothesis, random: Random): (DataSet, List[Double]) => Hypothesis =
    (dataSet, weights) =>
      learner(dataSet.withExamples(weightedReplicate(dataSet.examples, weights, dataSet.examples.size, random)))

  /** The decision trees of a random forest: each tree is learned from a bootstrap sample of the examples (drawn with
    * replacement, as many as the examples) and from a random subset of the attributes, each kept with probability
    * featureFraction (all the attributes if none is kept).
    */
  def randomForestTrees(dataSet: DataSet, n: Int, random: Random, featureFraction: Double = 0.7): List[DecisionTree] =
    List.fill(n) {
      val m        = dataSet.examples.size
      val bagged   = weightedSampleWithReplacement(m, dataSet.examples, List.fill(m)(1.0), random)
      val features = dataSet.attributes.filter(_ => random.nextDouble() < featureFraction)
      val attributes = if (features.isEmpty) dataSet.attributes else features
      // the sample keeps the values of the whole data set, also those it misses
      DecisionTreeLearning(dataSet.withExamples(bagged).copy(attributes = attributes), random)
    }

  /** The random forest: the majority vote of [[randomForestTrees]]. */
  def randomForest(dataSet: DataSet, n: Int, random: Random, featureFraction: Double = 0.7): Hypothesis = {
    val trees = randomForestTrees(dataSet, n, random, featureFraction)
    (example: Example) => mode(trees.map(_.classify(example)))
  }
}
