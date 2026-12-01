package aima.core.multiagent

import scala.annotation.tailrec

/** An optimal solution of a linear program max c<sup>T</sup> x subject to A x &le; b, x &ge; 0: the optimal value,
  * an optimal x and an optimal solution y of the dual program min b<sup>T</sup> y subject to A<sup>T</sup> y &ge; c,
  * y &ge; 0.
  *
  * @author Donato Meoli
  */
final case class LinearProgramSolution(value: Double, x: Vector[Double], dual: Vector[Double])

/** A small dense simplex method for the linear programs of section 18.2 (4th edition), where aima-python calls
  * scipy's linprog to solve zero-sum games.
  *
  * The program is max c<sup>T</sup> x subject to A x &le; b, x &ge; 0, with b &ge; 0, so that the slack variables
  * give a first feasible basis and no first phase is needed. The entering and leaving variables are chosen by Bland's
  * rule (the lowest index among the candidates), which prevents cycling on degenerate programs. The dual solution is
  * read in the objective row of the final tableau, under the slack variables.
  */
object LinearProgram {

  private val epsilon = 1e-12

  def maximize(c: Vector[Double], a: Vector[Vector[Double]], b: Vector[Double]): LinearProgramSolution = {
    require(b.forall(_ >= 0.0), "the right-hand sides must be nonnegative")
    val m = a.size
    val n = c.size
    val rows = a.indices.toVector.map { i =>
      (a(i) ++ Vector.tabulate(m)(k => if (k == i) 1.0 else 0.0)) :+ b(i)
    }
    val objective        = c.map(-_) ++ Vector.fill(m + 1)(0.0)
    val (tableau, basis) = solve(rows :+ objective, Vector.tabulate(m)(i => n + i))
    val z                = tableau(m)
    val last             = n + m
    val x = Vector.tabulate(n) { j =>
      basis.indexOf(j) match {
        case -1 => 0.0
        case i  => tableau(i)(last)
      }
    }
    LinearProgramSolution(z(last), x, Vector.tabulate(m)(i => z(n + i)))
  }

  @tailrec private def solve(t: Vector[Vector[Double]], basis: Vector[Int]): (Vector[Vector[Double]], Vector[Int]) = {
    val m    = basis.size
    val z    = t(m)
    val last = z.size - 1
    (0 until last).find(j => z(j) < -epsilon) match {
      case None => (t, basis)
      case Some(j) =>
        val ratios = (0 until m).toList.filter(i => t(i)(j) > epsilon).map(i => (i, t(i)(last) / t(i)(j)))
        ratios match {
          case Nil => throw new IllegalArgumentException("the linear program is unbounded")
          case _ =>
            val best = ratios.map(_._2).reduce((p, q) => math.min(p, q))
            val row  = ratios.filter(_._2 <= best + epsilon).minBy { case (i, _) => basis(i) }._1
            solve(pivot(t, row, j), basis.updated(row, j))
        }
    }
  }

  private def pivot(t: Vector[Vector[Double]], r: Int, j: Int): Vector[Vector[Double]] = {
    val row = t(r).map(_ / t(r)(j))
    t.indices.toVector.map { i =>
      if (i == r) row
      else {
        val factor = t(i)(j)
        t(i).zip(row).map { case (x, p) => x - factor * p }
      }
    }
  }
}
