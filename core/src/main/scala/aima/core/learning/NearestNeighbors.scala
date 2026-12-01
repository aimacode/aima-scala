package aima.core.learning

import scala.math.Ordering.Double.TotalOrdering

/** The k-nearest-neighbors classifier: an example is classified by the vote of the k training examples nearest to
  * it, and the value of the vote is the most common among them (the one of the nearest neighbor on ties).
  *
  * Section 18.8.1 (3rd edition; 19.7.1 in the 4th edition), after `NearestNeighborLearner` of aima-python. The
  * distance defaults to the Euclidean one, the Minkowski distance L<sup>2</sup>.
  *
  * @author Donato Meoli
  */
object NearestNeighbors {

  type Distance = (Vector[Double], Vector[Double]) => Double

  /** The Minkowski distance L<sup>p</sup>(x, y) = (&sum;<sub>i</sub> |x<sub>i</sub> &minus;
    * y<sub>i</sub>|<sup>p</sup>)<sup>1/p</sup>.
    */
  def minkowski(p: Double)(x: Vector[Double], y: Vector[Double]): Double =
    math.pow(x.zip(y).map { case (a, b) => math.pow(math.abs(a - b), p) }.sum, 1.0 / p)

  def euclidean(x: Vector[Double], y: Vector[Double]): Double =
    math.sqrt(x.zip(y).map { case (a, b) => (a - b) * (a - b) }.sum)

  def manhattan(x: Vector[Double], y: Vector[Double]): Double = x.zip(y).map { case (a, b) => math.abs(a - b) }.sum

  /** The fraction of the attributes on which x and y differ, the default distance of aima-python's data sets. */
  def meanBooleanError(x: Vector[Double], y: Vector[Double]): Double =
    x.zip(y).count { case (a, b) => a != b }.toDouble / x.size

  /** The k nearest training examples to the query, nearest first (in the order of the examples on ties). */
  def nearest[T](examples: List[(Vector[Double], T)], k: Int, query: Vector[Double], distance: Distance)
      : List[(Vector[Double], T)] =
    examples.sortBy { case (x, _) => distance(x, query) }.take(k)

  def apply[T](examples: List[(Vector[Double], T)], k: Int, distance: Distance = euclidean): Vector[Double] => T =
    query => Ensembles.mode(nearest(examples, k, query, distance).map(_._2))
}
