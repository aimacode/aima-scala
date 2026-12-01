package aima.core.learning

import aima.core.probability.temporal.Matrix

import scala.annotation.tailrec

/** Linear classifiers of examples (x, y) with y in {0, 1}: the hard threshold classifier learned by the perceptron
  * learning rule, and logistic regression.
  *
  * Sections 18.6.3 and 18.6.4 (3rd edition; 19.6.3 and 19.6.5 in the 4th edition), after `LinearLearner` and
  * `LogisticLinearLeaner` of aima-python. As in [[LinearRegression]], the weights have the weight of the dummy input
  * x<sub>0</sub> = 1 first.
  *
  * @author Donato Meoli
  */
object LinearClassifier {
  import LinearRegression.withDummy

  /** h<sub>w</sub>(x) = Threshold(w &middot; x), 1 if w &middot; x &ge; 0 and 0 otherwise. */
  def threshold(w: Vector[Double], x: Vector[Double]): Int = if (Matrix.dot(w, withDummy(x)) >= 0.0) 1 else 0

  /** h<sub>w</sub>(x) = Logistic(w &middot; x) = 1 / (1 + e<sup>&minus;w &middot; x</sup>). */
  def logistic(w: Vector[Double], x: Vector[Double]): Double = 1.0 / (1.0 + math.exp(-Matrix.dot(w, withDummy(x))))

  /** The perceptron learning rule w<sub>i</sub> &larr; w<sub>i</sub> + &alpha; (y &minus; h<sub>w</sub>(x))
    * x<sub>i</sub>, applied to one example at a time, in order, for at most maxEpochs passes over the examples, from
    * the weights 0: it stops after a pass without errors. On linearly separable examples it converges in a finite
    * number of updates (the perceptron convergence theorem), and from the weights 0 the learning rate only scales
    * the weights.
    */
  def perceptron(examples: List[(Vector[Double], Int)], learningRate: Double, maxEpochs: Int): Vector[Double] = {
    @tailrec def loop(w: Vector[Double], epoch: Int): Vector[Double] =
      if (epoch >= maxEpochs) w
      else {
        val (next, errors) = examples.foldLeft((w, 0)) {
          case ((weights, count), (x, y)) =>
            val error = y - threshold(weights, x)
            if (error == 0) (weights, count)
            else (weights.zip(withDummy(x)).map { case (wi, xi) => wi + learningRate * error * xi }, count + 1)
        }
        if (errors == 0) next else loop(next, epoch + 1)
      }

    loop(Vector.fill(examples.head._1.size + 1)(0.0), 0)
  }

  /** Logistic regression by stochastic gradient descent on the squared loss: w<sub>i</sub> &larr; w<sub>i</sub> +
    * &alpha; (y &minus; h<sub>w</sub>(x)) h<sub>w</sub>(x)(1 &minus; h<sub>w</sub>(x)) x<sub>i</sub>, one example
    * at a time, in order, for the given number of epochs from the weights 0.
    */
  def logisticRegression(examples: List[(Vector[Double], Int)], learningRate: Double, epochs: Int): Vector[Double] =
    (1 to epochs).foldLeft(Vector.fill(examples.head._1.size + 1)(0.0)) { (w, _) =>
      examples.foldLeft(w) {
        case (weights, (x, y)) =>
          val h = logistic(weights, x)
          val g = learningRate * (y - h) * h * (1.0 - h)
          weights.zip(withDummy(x)).map { case (wi, xi) => wi + g * xi }
      }
    }
}
