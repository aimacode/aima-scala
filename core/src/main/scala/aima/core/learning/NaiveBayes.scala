package aima.core.learning

import aima.core.learning.DataSet.{Example, Hypothesis}

import scala.math.Ordering.Double.TotalOrdering

/**
 * The mean and the sample standard deviation of each input of the examples of one class.
 *
 * @author Donato Meoli
 */
final case class ClassStatistics(means: Vector[Double], deviations: Vector[Double])

/** Naive Bayes classifiers: the class C of an example x<sub>1</sub>, ..., x<sub>n</sub> is the one that maximizes
  * P(C) &prod;<sub>i</sub> P(x<sub>i</sub> | C), the inputs being independent given the class.
  *
  * Section 20.2.2 (3rd edition; 20.2.2 in the 4th edition), after `NaiveBayesLearner`, `NaiveBayesDiscrete`,
  * `NaiveBayesContinuous` and `NaiveBayesSimple` of aima-python.
  */
object NaiveBayes {

  /** The classifier of discrete examples: the probabilities are counts with the given pseudocount (NaiveBayesDiscrete of
    * aima-python with smoothing = k), every value of the target and of each attribute in the data set starting with a
    * count of k: 1 is add-one smoothing, 0 the maximum-likelihood estimates; a value never seen in the data set has
    * probability 0. The classes are tried in the given order, which breaks the ties (all the classes at probability 0,
    * for instance, with the maximum-likelihood estimates) toward the first.
    */
  def discrete(dataSet: DataSet, pseudocount: Int, classes: List[String] = Nil): Hypothesis = {
    require(pseudocount >= 0, "the pseudocount must not be negative")
    val target  = dataSet.target
    val order   = if (classes.isEmpty) dataSet.targetValues else classes
    val total   = dataSet.examples.size + pseudocount * order.size
    val byClass = order.map(c => (c, dataSet.examples.filter(_.get(target).contains(c)))).toMap
    val values  = dataSet.attributes.map(a => (a, dataSet.values(a))).toMap

    def ratio(count: Int, size: Int): Double = if (size == 0) 0.0 else count.toDouble / size

    def p(attribute: String, value: Option[String], examples: List[Example]): Double = value match {
      case Some(v) if values(attribute).contains(v) =>
        ratio(pseudocount + examples.count(_.get(attribute).contains(v)), pseudocount * values(attribute).size + examples.size)
      case _ => 0.0
    }

    (example: Example) =>
      order.maxBy { c =>
        val examples = byClass(c)
        ratio(pseudocount + examples.size, total) * dataSet.attributes.map(a => p(a, example.get(a), examples)).product
      }
  }

  /** The classifier of discrete examples with add-one smoothing, in the order of the classes of the data set. */
  def discrete(dataSet: DataSet): Hypothesis = discrete(dataSet, 1)

  /** The means and the sample standard deviations of the inputs of each class. */
  def statistics[T](examples: List[(Vector[Double], T)]): Map[T, ClassStatistics] =
    examples.groupMap(_._2)(_._1).map {
      case (c, xs) =>
        val n          = xs.size.toDouble
        val means      = xs.transpose.map(_.sum / n).toVector
        val deviations = xs.transpose.zip(means).map {
          case (column, mean) => math.sqrt(column.map(v => (v - mean) * (v - mean)).sum / (n - 1.0))
        }.toVector
        (c, ClassStatistics(means, deviations))
    }

  /** The density of the normal distribution N(mean, deviation<sup>2</sup>) at x. */
  def gaussian(mean: Double, deviation: Double, x: Double): Double =
    math.exp(-0.5 * ((x - mean) / deviation) * ((x - mean) / deviation)) / (math.sqrt(2.0 * math.Pi) * deviation)

  /** The classifier of real-valued examples, where P(x<sub>i</sub> | C) is a Gaussian density with the mean and the
    * sample standard deviation of the input in the examples of class C, and P(C) is the frequency of the class.
    */
  def continuous[T](examples: List[(Vector[Double], T)]): Vector[Double] => T = {
    val stats   = statistics(examples)
    val classes = examples.map(_._2).distinct
    val prior   = examples.groupMapReduce(_._2)(_ => 1)(_ + _)
    x =>
      classes.maxBy { c =>
        val s = stats(c)
        prior(c).toDouble / examples.size *
          x.indices.map(i => gaussian(s.means(i), s.deviations(i), x(i))).product
      }
  }

  /** The classifier of sequences of items, given for each class its prior probability and the probability of an
    * item: the probability of a sequence is the product of those of its items.
    */
  def simple[T, A](classes: List[(T, Double, A => Double)]): Seq[A] => T =
    items =>
      classes.maxBy { case (_, prior, p) => prior * items.map(p).product }._1
}
