package aima.core.learning

import aima.core.probability.temporal.Matrix

import scala.annotation.tailrec
import scala.util.Random

/** A support vector machine: the examples x<sub>j</sub> with their labels y<sub>j</sub> &isin; {&minus;1, +1}, the
  * multipliers &alpha;<sub>j</sub> of the dual problem, the kernel and the intercept b. The classifier is
  * h(x) = sign(&sum;<sub>j</sub> &alpha;<sub>j</sub> y<sub>j</sub> K(x<sub>j</sub>, x) + b), the support vectors
  * being the examples with &alpha;<sub>j</sub> &gt; 0.
  *
  * @author Donato Meoli
  */
final case class SupportVectorMachine(
    examples: Vector[Vector[Double]],
    labels: Vector[Int],
    alphas: Vector[Double],
    b: Double,
    kernel: SupportVectorMachine.Kernel
) {

  def score(x: Vector[Double]): Double =
    examples.indices.map(j => alphas(j) * labels(j) * kernel(examples(j), x)).sum + b

  def classify(x: Vector[Double]): Int = if (score(x) >= 0.0) 1 else -1

  def supportVectors: Vector[Vector[Double]] = examples.indices.filter(alphas(_) > 1e-8).map(examples).toVector
}

/** Support vector machines (section 18.9 of the 3rd edition; 19.7.5 in the 4th edition), after `SVC` and
  * `MultiClassLearner` of aima-python, which solve the dual quadratic program with an external solver. Here the
  * soft-margin dual
  *
  * max<sub>&alpha;</sub> &sum;<sub>j</sub> &alpha;<sub>j</sub> &minus; &frac12; &sum;<sub>j,k</sub>
  * &alpha;<sub>j</sub> &alpha;<sub>k</sub> y<sub>j</sub> y<sub>k</sub> K(x<sub>j</sub>, x<sub>k</sub>) subject to
  * 0 &le; &alpha;<sub>j</sub> &le; C and &sum;<sub>j</sub> &alpha;<sub>j</sub> y<sub>j</sub> = 0
  *
  * is solved by the simplified sequential minimal optimization (SMO) of Platt: each step optimizes two multipliers
  * analytically, the first one violating the Karush-Kuhn-Tucker conditions by more than the tolerance and the second
  * one at random, until maxPasses passes over the multipliers change none of them (or maxIterations passes in all).
  */
object SupportVectorMachine {

  type Kernel = (Vector[Double], Vector[Double]) => Double

  def linearKernel(x: Vector[Double], y: Vector[Double]): Double = Matrix.dot(x, y)

  /** The polynomial kernel K(x, y) = (1 + x &middot; y)<sup>d</sup>. */
  def polynomialKernel(d: Int)(x: Vector[Double], y: Vector[Double]): Double = math.pow(1.0 + Matrix.dot(x, y), d.toDouble)

  /** The Gaussian kernel K(x, y) = exp(&minus;&gamma; |x &minus; y|<sup>2</sup>). */
  def rbfKernel(gamma: Double)(x: Vector[Double], y: Vector[Double]): Double =
    math.exp(-gamma * x.zip(y).map { case (a, b) => (a - b) * (a - b) }.sum)

  def train(
      examples: List[(Vector[Double], Int)],
      random: Random,
      c: Double = 1.0,
      kernel: Kernel = linearKernel,
      tolerance: Double = 1e-3,
      maxPasses: Int = 10,
      maxIterations: Int = 1000
  ): SupportVectorMachine = {
    val x = examples.map(_._1).toVector
    val y = examples.map(_._2).toVector
    val m = x.size
    val k = Vector.tabulate(m, m)((i, j) => kernel(x(i), x(j)))

    def f(alphas: Vector[Double], b: Double, i: Int): Double = (0 until m).map(j => alphas(j) * y(j) * k(j)(i)).sum + b

    // one SMO step on the multipliers i and j, if it changes them
    def step(alphas: Vector[Double], b: Double, i: Int, j: Int): Option[(Vector[Double], Double)] = {
      val ei = f(alphas, b, i) - y(i)
      val ej = f(alphas, b, j) - y(j)
      val (ai, aj) = (alphas(i), alphas(j))
      val (low, high) =
        if (y(i) != y(j)) (math.max(0.0, aj - ai), math.min(c, c + aj - ai))
        else (math.max(0.0, ai + aj - c), math.min(c, ai + aj))
      val eta = 2.0 * k(i)(j) - k(i)(i) - k(j)(j)
      if (high - low < 1e-12 || eta >= 0.0) None
      else {
        val newAj = math.min(high, math.max(low, aj - y(j) * (ei - ej) / eta))
        if (math.abs(newAj - aj) < 1e-5) None
        else {
          val newAi = ai + y(i) * y(j) * (aj - newAj)
          val b1    = b - ei - y(i) * (newAi - ai) * k(i)(i) - y(j) * (newAj - aj) * k(i)(j)
          val b2    = b - ej - y(i) * (newAi - ai) * k(i)(j) - y(j) * (newAj - aj) * k(j)(j)
          val newB =
            if (newAi > 0.0 && newAi < c) b1
            else if (newAj > 0.0 && newAj < c) b2
            else (b1 + b2) / 2.0
          Some((alphas.updated(i, newAi).updated(j, newAj), newB))
        }
      }
    }

    // a pass over the multipliers, with the number of them that changed
    def pass(alphas: Vector[Double], b: Double): (Vector[Double], Double, Int) =
      (0 until m).foldLeft((alphas, b, 0)) {
        case ((as, bias, changed), i) =>
          val ei = f(as, bias, i) - y(i)
          if ((y(i) * ei < -tolerance && as(i) < c) || (y(i) * ei > tolerance && as(i) > 0.0)) {
            val j = (i + 1 + random.nextInt(m - 1)) % m
            step(as, bias, i, j).fold((as, bias, changed)) { case (nas, nb) => (nas, nb, changed + 1) }
          } else (as, bias, changed)
      }

    @tailrec def loop(alphas: Vector[Double], b: Double, passes: Int, iteration: Int): (Vector[Double], Double) =
      if (passes >= maxPasses || iteration >= maxIterations) (alphas, b)
      else {
        val (nextAlphas, nextB, changed) = pass(alphas, b)
        loop(nextAlphas, nextB, if (changed == 0) passes + 1 else 0, iteration + 1)
      }

    val (alphas, b) = loop(Vector.fill(m)(0.0), 0.0, 0, 0)
    SupportVectorMachine(x, y, alphas, b, kernel)
  }

  /** A multiclass classifier by one-versus-one voting: a machine for each pair of classes, trained on the examples
    * of the two, votes for one of them, and the class with the most votes wins (the first one in the order of the
    * classes on ties).
    */
  def multiclass[T](
      examples: List[(Vector[Double], T)],
      random: Random,
      c: Double = 1.0,
      kernel: Kernel = linearKernel
  ): Vector[Double] => T = {
    val classes = examples.map(_._2).distinct
    val machines = for {
      (a, i) <- classes.zipWithIndex
      b      <- classes.drop(i + 1)
    } yield {
      val pair = examples.collect { case (x, t) if t == a => (x, 1); case (x, t) if t == b => (x, -1) }
      (a, b, train(pair, random, c, kernel))
    }
    x => {
      val votes = machines.map { case (a, b, svm) => if (svm.classify(x) > 0) a else b }
      classes.maxBy(t => votes.count(_ == t))
    }
  }
}
