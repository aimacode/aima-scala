package aima.core.robotics

import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class MonteCarloLocalizationSpec extends Specification {

  val grid: GridMap = GridMap(
    Vector(
      "..........",
      ".##...#...",
      "....#.....",
      "#.....##..",
      "...#......"
    )
  )

  def scan(pose: Pose): Vector[Double] = Vector.tabulate(4)(j => grid.rayCast(j, pose))

  "The range sensors of the grid map" should {
    "read 2 cells ahead, 2 to the right, 1 behind and 0 to the left from row 2, column 1, heading east" in {
      scan(Pose(2, 1, 1)) must beEqualTo(Vector(2.0, 2.0, 1.0, 0.0))
    }
  }

  "Monte Carlo localization" should {
    "concentrate the particles on the true pose after sensing in place and moving one cell forward" in {
      val random = new Random(1L)
      val motion = grid.motionModel(0.1)
      val sensor = grid.sensorModel(0.5)
      val start  = Pose(2, 1, 1)
      val moved  = Pose(2, 2, 1)

      val first =
        MonteCarloLocalization[Pose, Velocity](Velocity(0, 0), scan(start), 2000, motion, sensor, grid, Vector.empty, random)
      val second =
        MonteCarloLocalization[Pose, Velocity](Velocity(1, 0), scan(moved), 2000, motion, sensor, grid, first, random)

      second.size must beEqualTo(2000)
      (second.count(_ == moved) > 1600) must beTrue
    }
  }

  "Weighted sampling with replacement" should {
    "never draw a sample of weight 0" in {
      val drawn = MonteCarloLocalization.weightedSampleWithReplacement(100, Vector("a", "b", "c"), Vector(0.0, 1.0, 0.0), new Random(2L))
      drawn.distinct must beEqualTo(Vector("b"))
    }
  }
}
