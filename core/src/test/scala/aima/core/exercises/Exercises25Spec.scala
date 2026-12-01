package aima.core.exercises

import aima.core.robotics.{GridMap, MonteCarloLocalization, Pose, Velocity}
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * Tests of the exercises of chapter 25 (Robotics) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises25Spec extends Specification {

  // 25-Robotics/ex_2
  "ch25_ex2: Monte Carlo localization concentrates the particles near the true pose after a few moves" in {
    val grid = GridMap(
      Vector(
        "............",
        ".#..##...#..",
        ".#......##..",
        "....#.......",
        "##.....#..#.",
        "......#....."
      )
    )
    val random = new Random(252L)
    val motion = grid.motionModel(0.1)
    val sensor = grid.sensorModel(0.5)
    def scan(pose: Pose): Vector[Double] = Vector.tabulate(4)(j => grid.rayCast(j, pose))
    val exact = grid.motionModel(0.0)
    val moves = List(Velocity(0, 0), Velocity(1, 0), Velocity(1, 0), Velocity(0, 1), Velocity(1, 0), Velocity(1, 0))
    val (truth, particles) = moves.foldLeft((Pose(3, 1, 1), Vector.empty[Pose])) {
      case ((pose, samples), a) =>
        val next = exact(pose, a, random)
        (next, MonteCarloLocalization[Pose, Velocity](a, scan(next), 1000, motion, sensor, grid, samples, random))
    }
    val near = particles.count(p => p.heading == truth.heading && math.abs(p.row - truth.row) + math.abs(p.col - truth.col) <= 1)
    near must beGreaterThan(500)
  }
}
