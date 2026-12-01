package aima.core.learning

import aima.core.learning.SupportVectorMachine.{linearKernel, Kernel}

import scala.annotation.tailrec

/** A support vector regressor: the examples x<sub>j</sub>, the coefficients &beta;<sub>j</sub> =
  * &alpha;<sub>j</sub><sup>+</sup> &minus; &alpha;<sub>j</sub><sup>&minus;</sup> of the dual problem and the kernel.
  * The prediction is h(x) = &sum;<sub>j</sub> &beta;<sub>j</sub> (K(x<sub>j</sub>, x) + 1), the intercept b =
  * &sum;<sub>j</sub> &beta;<sub>j</sub> being absorbed in the kernel, and the support vectors are the examples with
  * &beta;<sub>j</sub> &ne; 0, those on or outside the tube of half-width &epsilon; around h.
  *
  * @author Donato Meoli
  */
final case class SupportVectorRegression(examples: Vector[Vector[Double]], betas: Vector[Double], kernel: Kernel) {

  def b: Double = betas.sum

  def predict(x: Vector[Double]): Double =
    examples.indices.map(j => betas(j) * (kernel(examples(j), x) + 1.0)).sum

  def supportVectors: Vector[Vector[Double]] = examples.indices.filter(i => math.abs(betas(i)) > 1e-8).map(examples).toVector
}

/** Support vector regression with the &epsilon;-insensitive loss (section 19.7.5 of the 4th edition), after `SVR` of
  * aima-python, which solves the dual quadratic program with an external solver. Here the dual
  *
  * min<sub>&beta;</sub> &frac12; &sum;<sub>j,k</sub> &beta;<sub>j</sub> &beta;<sub>k</sub> K&prime;(x<sub>j</sub>,
  * x<sub>k</sub>) &minus; &sum;<sub>j</sub> y<sub>j</sub> &beta;<sub>j</sub> + &epsilon; &sum;<sub>j</sub>
  * |&beta;<sub>j</sub>| subject to &minus;C &le; &beta;<sub>j</sub> &le; C,
  *
  * with K&prime; = K + 1 so that the intercept is part of the kernel (and is regularized with the weights, which
  * removes the constraint &sum;<sub>j</sub> &beta;<sub>j</sub> = 0), is solved by coordinate descent: each step
  * minimizes the objective in one &beta;<sub>j</sub>, a soft thresholding of the residual clipped to [&minus;C, C],
  * until a pass over the coefficients changes none by more than the tolerance (or maxPasses passes in all).
  */
object SupportVectorRegression {

  def train(
      examples: List[(Vector[Double], Double)],
      c: Double = 1.0,
      epsilon: Double = 0.1,
      kernel: Kernel = linearKernel,
      tolerance: Double = 1e-9,
      maxPasses: Int = 10000
  ): SupportVectorRegression = {
    val x = examples.map(_._1).toVector
    val y = examples.map(_._2).toVector
    val m = x.size
    val k = Vector.tabulate(m, m)((i, j) => kernel(x(i), x(j)) + 1.0)

    // the minimizer of the objective in beta(j), the others being fixed
    def coordinate(betas: Vector[Double], j: Int): Double = {
      val g         = (0 until m).filter(_ != j).map(i => k(j)(i) * betas(i)).sum - y(j)
      val threshold = math.signum(g) * math.max(math.abs(g) - epsilon, 0.0)
      math.max(-c, math.min(c, -threshold / k(j)(j)))
    }

    @tailrec def loop(betas: Vector[Double], passes: Int): Vector[Double] = {
      val (next, change) = (0 until m).foldLeft((betas, 0.0)) {
        case ((bs, largest), j) =>
          val bj = coordinate(bs, j)
          (bs.updated(j, bj), math.max(largest, math.abs(bj - bs(j))))
      }
      if (change < tolerance || passes + 1 >= maxPasses) next else loop(next, passes + 1)
    }

    SupportVectorRegression(x, loop(Vector.fill(m)(0.0), 0), kernel)
  }
}
