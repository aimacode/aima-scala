package aima.core.learning

import aima.core.probability.temporal.Matrix

/** Linear regression, i.e., fitting the linear hypothesis h<sub>w</sub>(x) = w<sub>0</sub> + &sum;<sub>i</sub>
  * w<sub>i</sub> x<sub>i</sub> to examples (x, y) with real-valued y by minimizing the squared loss.
  *
  * Sections 18.6.1 and 18.6.2 (3rd edition; 19.6.1 and 19.6.2 in the 4th edition), after `LinearLearner` of
  * aima-python. The weights are a vector whose first element is the intercept w<sub>0</sub>, the weight of the dummy
  * input x<sub>0</sub> = 1.
  *
  * @author Donato Meoli
  */
object LinearRegression {

  /** The input with the dummy x<sub>0</sub> = 1 in front. */
  def withDummy(x: Vector[Double]): Vector[Double] = 1.0 +: x

  def predict(w: Vector[Double], x: Vector[Double]): Double = Matrix.dot(w, withDummy(x))

  /** The closed-form solution of univariate linear regression (section 18.6.1 of the 3rd edition; 19.6.1 in the
    * 4th edition): w<sub>1</sub> = (N &sum; xy &minus; &sum; x &sum; y) / (N &sum; x<sup>2</sup> &minus; (&sum;
    * x)<sup>2</sup>) and w<sub>0</sub> = (&sum; y &minus; w<sub>1</sub> &sum; x) / N, returned as (w<sub>0</sub>,
    * w<sub>1</sub>).
    */
  def univariate(points: List[(Double, Double)]): (Double, Double) = {
    val n   = points.size.toDouble
    val sx  = points.map(_._1).sum
    val sy  = points.map(_._2).sum
    val sxy = points.map { case (x, y) => x * y }.sum
    val sxx = points.map { case (x, _) => x * x }.sum
    val w1  = (n * sxy - sx * sy) / (n * sxx - sx * sx)
    ((sy - w1 * sx) / n, w1)
  }

  /** The weights that minimize the squared loss, by the normal equation w* = (X<sup>T</sup>X)<sup>&minus;1</sup>
    * X<sup>T</sup>y (section 18.6.2 of the 3rd edition; 19.6.2 in the 4th edition), where the rows of the data
    * matrix X are the inputs with the dummy input.
    */
  def normalEquation(examples: List[(Vector[Double], Double)]): Vector[Double] = {
    val x  = examples.map { case (input, _) => withDummy(input) }.toVector
    val y  = examples.map(_._2).toVector
    val xt = x.transpose
    Matrix.times(Matrix.multiply(Matrix.inverse(Matrix.multiply(xt, x)), xt), y)
  }

  /** Batch gradient descent on the squared loss averaged over the examples (section 18.6.2 of the 3rd edition;
    * 19.6.2 in the 4th edition): w<sub>i</sub> &larr; w<sub>i</sub> + &alpha; (1/N) &sum;<sub>j</sub>
    * x<sub>j,i</sub> (y<sub>j</sub> &minus; h<sub>w</sub>(x<sub>j</sub>)), for the given number of epochs from the
    * initial weights.
    */
  def gradientDescent(
      examples: List[(Vector[Double], Double)],
      learningRate: Double,
      epochs: Int,
      initial: Vector[Double]
  ): Vector[Double] = {
    val n = examples.size.toDouble
    (1 to epochs).foldLeft(initial) { (w, _) =>
      val errors = examples.map { case (x, y) => (withDummy(x), y - Matrix.dot(w, withDummy(x))) }
      w.indices.toVector.map(i => w(i) + learningRate * errors.map { case (x, err) => x(i) * err }.sum / n)
    }
  }

  /** The coefficient of determination R<sup>2</sup> = 1 &minus; &sum; (y &minus; h(x))<sup>2</sup> / &sum; (y
    * &minus; mean(y))<sup>2</sup> of the predictions on the examples.
    */
  def r2Score(h: Vector[Double] => Double, examples: List[(Vector[Double], Double)]): Double = {
    val mean     = examples.map(_._2).sum / examples.size
    val residual = examples.map { case (x, y) => (y - h(x)) * (y - h(x)) }.sum
    val total    = examples.map { case (_, y) => (y - mean) * (y - mean) }.sum
    1.0 - residual / total
  }
}
