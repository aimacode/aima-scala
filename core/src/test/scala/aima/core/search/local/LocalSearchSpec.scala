package aima.core.search.local

import aima.core.search.problems.PeakFindingProblem
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class LocalSearchSpec extends Specification {

  val unimodal: List[List[Int]] = List(List(1, 2, 3), List(2, 3, 4), List(3, 4, 5))

  "hill climbing must climb to the peak of its slope" in {
    val first = PeakFindingProblem((0, 0), List(List(0, 5, 10, 20), List(-3, 7, 11, 5)))
    HillClimbing(first.value)(first) must beEqualTo((0, 3))
    val grid   = List(List(0, 5, 10, 8), List(-3, 7, 9, 999), List(1, 2, 5, 11))
    val second = PeakFindingProblem((0, 0), grid)
    HillClimbing(second.value)(second) must beEqualTo((0, 2))
    val third = PeakFindingProblem((2, 0), grid)
    HillClimbing(third.value)(third) must beEqualTo((1, 3))
  }

  "every local search must climb to the single peak of a unimodal grid" in {
    val problem = PeakFindingProblem((0, 0), unimodal)
    StochasticHillClimbing(problem.value)(problem, new Random(0)) must beEqualTo((2, 2))
    FirstChoiceHillClimbing(problem.value)(problem, new Random(0)) must beEqualTo((2, 2))
    LocalBeamSearch(problem.value)(problem, k = 3) must beEqualTo((2, 2))
    RandomRestartHillClimbing(problem.value)(
      problem,
      (random: Random) => (random.nextInt(3), random.nextInt(3)),
      new Random(0),
      restarts = 5
    ) must beEqualTo((2, 2))
  }

  "random-restart hill climbing must find the global peak that hill climbing from the corner misses" in {
    val grid    = List(List(0, 5, 10, 8), List(-3, 7, 9, 999), List(1, 2, 5, 11))
    val problem = PeakFindingProblem((0, 0), grid)
    val all     = for { x <- 0 until 3; y <- 0 until 4 } yield (x, y)
    // a restart from every square of the grid, in turn
    val squares = Iterator.continually(all).flatten
    RandomRestartHillClimbing(problem.value)(problem, (_: Random) => squares.next(), new Random(0), all.size) must
      beEqualTo((1, 3))
  }

  "local beam search from two states must follow the better one to the global peak" in {
    val problem = PeakFindingProblem((0, 0), List(List(0, 5, 10, 8), List(-3, 7, 9, 999), List(1, 2, 5, 11)))
    LocalBeamSearch.fromStates(problem.value)(problem, List((0, 0), (2, 2))) must beEqualTo((1, 3))
    // from (0, 0) and (2, 0) both states of the beam climb to (0, 2), as hill climbing from (0, 0) does
    LocalBeamSearch.fromStates(problem.value)(problem, List((0, 0), (2, 0))) must beEqualTo((0, 2))
  }

  "on a grid of a single cell every local search must stay at the start" in {
    val single = PeakFindingProblem((0, 0), List(List(7)))
    HillClimbing(single.value)(single) must beEqualTo((0, 0))
    LocalBeamSearch(single.value)(single, k = 1) must beEqualTo((0, 0))
    StochasticHillClimbing(single.value)(single, new Random(1L)) must beEqualTo((0, 0))
    FirstChoiceHillClimbing(single.value)(single, new Random(1L)) must beEqualTo((0, 0))
  }

  "on a plateau hill climbing must stop at the start, since no neighbor is strictly higher" in {
    val flat = PeakFindingProblem((1, 1), List(List(4, 4, 4), List(4, 4, 4)))
    HillClimbing(flat.value)(flat) must beEqualTo((1, 1))
    LocalBeamSearch(flat.value)(flat, k = 2) must beEqualTo((1, 1))
  }
}
