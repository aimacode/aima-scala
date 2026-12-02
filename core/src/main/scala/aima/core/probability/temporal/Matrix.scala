package aima.core.probability.temporal

import scala.math.Ordering.Double.TotalOrdering

/**
 * The few operations on vectors and matrices (as rows) that the matrix algorithms of hidden Markov models need.
 *
 * @author Donato Meoli
 */
object Matrix {

  def identity(n: Int): Vector[Vector[Double]] = Vector.tabulate(n, n)((i, j) => if (i == j) 1.0 else 0.0)

  def diagonal(d: Vector[Double]): Vector[Vector[Double]] =
    Vector.tabulate(d.size, d.size)((i, j) => if (i == j) d(i) else 0.0)

  def dot(a: Vector[Double], b: Vector[Double]): Double = a.zip(b).map { case (x, y) => x * y }.sum

  /** The elementwise product of two vectors. */
  def pointwise(a: Vector[Double], b: Vector[Double]): Vector[Double] = a.zip(b).map { case (x, y) => x * y }

  /** The vector scaled to sum to 1 (the &alpha; of the book), undefined for evidence of probability 0. */
  def normalize(v: Vector[Double]): Vector[Double] = {
    val total = v.sum
    require(total > 0, "cannot normalize a vector that sums to 0: the evidence has probability 0")
    v.map(_ / total)
  }

  /** The product m v of a matrix and a column vector. */
  def times(m: Vector[Vector[Double]], v: Vector[Double]): Vector[Double] = m.map(row => dot(row, v))

  def multiply(a: Vector[Vector[Double]], b: Vector[Vector[Double]]): Vector[Vector[Double]] = {
    val columns = b.transpose
    a.map(row => columns.map(column => dot(row, column)))
  }

  /** The inverse of a nonsingular square matrix, by Gauss-Jordan elimination with partial pivoting. */
  def inverse(m: Vector[Vector[Double]]): Vector[Vector[Double]] = {
    val n         = m.size
    val augmented = m.zip(identity(n)).map { case (row, id) => row ++ id }
    val reduced = (0 until n).foldLeft(augmented) { (a, col) =>
      val pivot    = (col until n).maxBy(r => math.abs(a(r)(col)))
      val swapped  = a.updated(col, a(pivot)).updated(pivot, a(col))
      val pivotRow = swapped(col).map(_ / swapped(col)(col))
      swapped.indices.toVector.map { r =>
        if (r == col) pivotRow
        else {
          val factor = swapped(r)(col)
          swapped(r).zip(pivotRow).map { case (x, p) => x - factor * p }
        }
      }
    }
    reduced.map(_.drop(n))
  }
}
