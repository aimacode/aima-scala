package aima.core.learning

import aima.core.learning.DataSet.{Example, Hypothesis}

import scala.annotation.tailrec

/**
  * <pre>
  * function ADABOOST(examples, L, K) returns a hypothesis
  *   inputs: examples, set of N labeled examples (x<sub>1</sub>, y<sub>1</sub>), ..., (x<sub>N</sub>, y<sub>N</sub>)
  *           L, a learning algorithm
  *           K, the number of hypotheses in the ensemble
  *   local variables: w, a vector of N example weights, initially all 1/N
  *                    h, a vector of K hypotheses
  *                    z, a vector of K hypothesis weights
  *
  *   &epsilon; &larr; a small positive number, used to avoid division by zero
  *   for k = 1 to K do
  *     h[k] &larr; L(examples, w)
  *     error &larr; 0
  *     for j = 1 to N do   // Compute the total error for h[k]
  *       if h[k](x<sub>j</sub>) &ne; y<sub>j</sub> then error &larr; error + w[j]
  *     if error &gt; 1/2 then break from loop
  *     error &larr; min(error, 1 &minus; &epsilon;)
  *     for j = 1 to N do   // Give more weight to the examples h[k] got wrong
  *       if h[k](x<sub>j</sub>) = y<sub>j</sub> then w[j] &larr; w[j] &middot; error/(1 &minus; error)
  *     w &larr; NORMALIZE(w)
  *     z[k] &larr; &frac12; log((1 &minus; error)/error)   // Give more weight to accurate h[k]
  *   return Function(x) : &sum; z<sub>i</sub> h<sub>i</sub>(x)
  * </pre>
  *
  * Figure 18.34 (3rd edition; 19.25 in the 4th edition).
  *
  * The returned hypothesis is the weighted majority of the caption: the target value with the largest sum of the
  * weights z of the hypotheses that predict it (the sum of the pseudocode when the values are -1 and 1). The error
  * is kept in [&epsilon;, 1 &minus; &epsilon;], so that a hypothesis with no error gets a large but finite weight.
  *
  * @author Donato Meoli
  */
object AdaBoost {

  /** A learner that takes a weight for each example of the data set. */
  type WeightedLearner = (DataSet, Vector[Double]) => Hypothesis

  def apply(dataSet: DataSet, l: WeightedLearner, k: Int, epsilon: Double = 1e-10): Hypothesis = {
    val examples = dataSet.examples.toVector
    val n        = examples.size
    val target   = dataSet.target

    def correct(h: Hypothesis, e: Example): Boolean = e.get(target).contains(h(e))

    @tailrec def loop(i: Int, w: Vector[Double], ensemble: List[(Hypothesis, Double)]): List[(Hypothesis, Double)] =
      if (i > k) ensemble
      else {
        val h     = l(dataSet, w)
        val error = examples.indices.collect { case j if !correct(h, examples(j)) => w(j) }.sum
        if (error > 0.5) ensemble
        else {
          val clipped = math.min(math.max(error, epsilon), 1 - epsilon)
          val updated = examples.indices.map { j =>
            if (correct(h, examples(j))) w(j) * clipped / (1 - clipped) else w(j)
          }.toVector
          val total = updated.sum
          loop(i + 1, updated.map(_ / total), (h, 0.5 * math.log((1 - clipped) / clipped)) :: ensemble)
        }
      }

    weightedMajority(loop(1, Vector.fill(n)(1.0 / n), Nil).reverse, dataSet.targetValues)
  }

  /** The value with the largest total weight of the hypotheses that predict it (the first value on ties). */
  def weightedMajority(ensemble: List[(Hypothesis, Double)], values: List[String]): Hypothesis = { (x: Example) =>
    val votes = ensemble.groupMapReduce(_._1(x))(_._2)(_ + _)
    values.foldLeft(Option.empty[(String, Double)]) { (best, v) =>
      val vote = votes.getOrElse(v, 0.0)
      best match {
        case Some((_, bestVote)) if bestVote >= vote => best
        case _                                       => Some((v, vote))
      }
    }.map(_._1).getOrElse(values.headOption.getOrElse(""))
  }

  /** A decision stump learned on weighted examples: the attribute whose branches, each predicting the value of
    * largest weight among its examples, have the least weighted error (the first attribute on ties).
    */
  val decisionStump: WeightedLearner = { (dataSet: DataSet, w: Vector[Double]) =>
    val weighted = dataSet.examples.zip(w)

    def branches(attribute: String): Map[String, String] =
      dataSet.values(attribute).map { v =>
        val totals = dataSet.targetValues.map { t =>
          (t, weighted.collect { case (e, we) if e.get(attribute).contains(v) && e.get(dataSet.target).contains(t) => we }.sum)
        }
        v -> totals.foldLeft(totals.head) { (best, current) => if (current._2 > best._2) current else best }._1
      }.toMap

    def error(attribute: String, predict: Map[String, String]): Double =
      weighted.collect { case (e, we) if e.get(attribute).flatMap(predict.get) != e.get(dataSet.target) => we }.sum

    val stumps = dataSet.attributes.map { a =>
      val predict = branches(a)
      (a, predict, error(a, predict))
    }
    val (attribute, predict, _) = stumps.foldLeft(stumps.head) { (best, current) =>
      if (current._3 < best._3 - 1e-12) current else best
    }
    val default = dataSet.targetValues.headOption.getOrElse("")
    (x: Example) => x.get(attribute).flatMap(predict.get).getOrElse(default)
  }
}
