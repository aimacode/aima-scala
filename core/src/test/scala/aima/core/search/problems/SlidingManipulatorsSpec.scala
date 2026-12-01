package aima.core.search.problems

import org.specs2.mutable.Specification

/**
  * @author Donato Meoli
  */
class SlidingManipulatorsSpec extends Specification {

  private val problem = SlidingManipulators((-5.0, 5.0), (5.0, -5.0))

  "the sliding manipulators" should {
    "let the blocks touch but not overlap" in {
      SlidingManipulators.isFree((2.0, 0.0)) must beTrue
      SlidingManipulators.isFree((1.5, 1.5)) must beFalse
      SlidingManipulators.blocksDistance((5.0, 6.0)) must beCloseTo(5.0, 1e-12)
      SlidingManipulators.blocksDistance((2.0, 0.0)) must_== 0.0
    }
    "move one block by one step along its rod, inside the limits and the free space" in {
      problem.actions((-5.0, 5.0)) must_== List((0.5, 0.0), (-0.5, 0.0), (0.0, 0.5), (0.0, -0.5))
      problem.actions((10.0, 2.0)).map(problem.result((10.0, 2.0), _)) must_== List((9.5, 2.0), (10.0, 2.5), (10.0, 1.5))
      // B at y = 2 cannot go down while A is in the middle
      problem.actions((0.0, 2.0)).map(problem.result((0.0, 2.0), _)) must_== List((0.5, 2.0), (-0.5, 2.0), (0.0, 2.5))
    }
    "value a configuration by minus the potential, infinite when the blocks touch" in {
      problem.value((5.0, -5.0)) must beCloseTo(-1.0 / 18, 1e-12)
      problem.value((2.0, 0.0)) must_== Double.NegativeInfinity
      problem.copy(potential = Some(s => s._1)).value((3.0, 0.0)) must_== -3.0
    }
  }
}
