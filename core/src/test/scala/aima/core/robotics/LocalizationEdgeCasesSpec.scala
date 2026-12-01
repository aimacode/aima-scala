package aima.core.robotics

import org.specs2.mutable.Specification

import scala.util.Random

/** The edge cases of Monte Carlo localization: no samples, which makes it draw them from the map, and a map of a
  * single cell with a single particle.
  *
  * @author Donato Meoli
  */
class LocalizationEdgeCasesSpec extends Specification {

  "Monte Carlo localization" should {
    "draw the samples from the free cells of the map when it has none" in {
      val grid    = GridMap(Vector("..#", "#.."))
      val samples = MonteCarloLocalization[Pose, Velocity](Velocity(0, 0), Vector.empty, 50, grid.motionModel(0.0),
        grid.sensorModel(0.5), grid, Vector.empty, new Random(1L))
      (samples.size must_== 50) and (samples.forall(p => grid.isFree(p.row, p.col)) must beTrue)
    }
    "keep a single particle in the only cell of the map" in {
      val cell    = GridMap(Vector("."))
      val samples = MonteCarloLocalization[Pose, Velocity](Velocity(1, 1), Vector(0.0), 1, cell.motionModel(0.0),
        cell.sensorModel(0.5), cell, Vector(Pose(0, 0, 0)), new Random(2L))
      samples.map(p => (p.row, p.col)) must_== Vector((0, 0))
    }
  }
}
