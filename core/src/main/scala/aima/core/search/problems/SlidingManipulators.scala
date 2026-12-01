package aima.core.search.problems

import aima.core.search.Problem

/**
  * The configuration space of exercises 25.3 and 25.4 (3rd edition): two square blocks of side 2, A sliding along
  * the x-axis and B along the y-axis, both between -limit and limit; the configuration (x, y) puts the centre of A
  * at (x, 0) and that of B at (0, y), and the blocks may touch but not overlap. The space is discretized with the
  * given step, and hill climbing on [[value]] descends the potential, by default that of exercise 25.4:
  * D(A, Goal)<sup>2</sup> + D(B, Goal)<sup>2</sup> + 1 / D(A, B)<sup>2</sup>.
  *
  * @author Donato Meoli
  */
final case class SlidingManipulators(
    initialState: (Double, Double),
    goal: (Double, Double),
    step: Double = 0.5,
    limit: Double = 10.0,
    potential: Option[((Double, Double)) => Double] = None
) extends Problem[(Double, Double), (Double, Double)] {
  import SlidingManipulators._

  def isGoalState(state: (Double, Double)): Boolean = state == goal

  /** Move A or B by one step, staying on the rods and in free space. */
  def actions(state: (Double, Double)): List[(Double, Double)] =
    List((step, 0.0), (-step, 0.0), (0.0, step), (0.0, -step)).filter { move =>
      val (x, y) = result(state, move)
      math.abs(x) <= limit && math.abs(y) <= limit && isFree((x, y))
    }

  def result(state: (Double, Double), action: (Double, Double)): (Double, Double) =
    (state._1 + action._1, state._2 + action._2)

  def stepCost(state: (Double, Double), action: (Double, Double), childPrime: (Double, Double)): Int = 1

  /** D(A, Goal)<sup>2</sup> + D(B, Goal)<sup>2</sup> + 1 / D(A, B)<sup>2</sup>, infinite when the blocks touch. */
  def defaultPotential(state: (Double, Double)): Double = {
    val d = blocksDistance(state)
    math.pow(state._1 - goal._1, 2.0) + math.pow(state._2 - goal._2, 2.0) + (if (d > 0) 1 / (d * d) else Double.PositiveInfinity)
  }

  /** Hill climbing maximizes, so the value is minus the potential. */
  def value(state: (Double, Double)): Double = -potential.fold(defaultPotential(state))(_(state))
}

object SlidingManipulators {

  /** The blocks do not overlap (touching is allowed). */
  def isFree(state: (Double, Double)): Boolean = math.abs(state._1) >= 2 || math.abs(state._2) >= 2

  /** The distance between the closest points of A and B. */
  def blocksDistance(state: (Double, Double)): Double =
    math.hypot(math.max(0.0, math.abs(state._1) - 2), math.max(0.0, math.abs(state._2) - 2))
}
