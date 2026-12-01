package aima.core.search.local

import aima.core.search.Problem
import aima.core.search.local.SimulatedAnnealingSearch.BasicSchedule
import aima.core.search.local.set.NonEmptySet
import aima.core.search.problems.PeakFindingProblem
import org.specs2.mutable.Specification

import scala.concurrent.duration._
import scala.util.Random

/** The edge cases of local search: a start already at the peak, no restarts, no time, a temperature of 0, a problem
  * without moves and a population of a single individual.
  *
  * @author Donato Meoli
  */
class LocalSearchEdgeCasesSpec extends Specification with GeneticAlgorithm[String] {
  import GeneticAlgorithm.StringIndividual._

  val unimodal: List[List[Int]] = List(List(1, 2, 3), List(2, 3, 4), List(3, 4, 5))

  // a counter that every move raises by one, so that every move goes uphill
  final class Counter(moves: List[String]) extends Problem[Int, String] {
    def initialState: Int                                    = 0
    def isGoalState(state: Int): Boolean                     = false
    def actions(state: Int): List[String]                    = moves
    def result(state: Int, action: String): Int              = state + 1
    def stepCost(state: Int, action: String, next: Int): Int = 1
  }

  val counterValue: Int => Double = _.toDouble

  "Hill climbing from the peak" should {
    "stay at the peak, with every variant" in {
      val atPeak = PeakFindingProblem((2, 2), unimodal)
      HillClimbing(atPeak.value)(atPeak) must beEqualTo((2, 2))
      StochasticHillClimbing(atPeak.value)(atPeak, new Random(1L)) must beEqualTo((2, 2))
      FirstChoiceHillClimbing(atPeak.value)(atPeak, new Random(1L)) must beEqualTo((2, 2))
      RandomRestartHillClimbing(atPeak.value)(atPeak, (_: Random) => (2, 2), new Random(1L), restarts = 3) must
        beEqualTo((2, 2))
    }
  }

  "Random-restart hill climbing with no restarts" should {
    "climb once from the first random state" in {
      val problem = PeakFindingProblem((0, 0), unimodal)
      RandomRestartHillClimbing(problem.value)(problem, (_: Random) => (0, 0), new Random(1L), restarts = 0) must
        beEqualTo((2, 2))
    }
  }

  "The peak-finding problem on an empty grid" should {
    "have no cell and no moves" in {
      val empty = PeakFindingProblem((0, 0), Nil)
      (empty.inside((0, 0)) must beFalse) and (empty.actions((0, 0)) must beEmpty)
    }
  }

  "Simulated annealing" should {
    "return the initial state when the schedule starts at temperature 0" in {
      val frozen = BasicSchedule.schedule(BasicSchedule.ScheduleParams(k = 0, lam = 0.045d, limit = 100))
      SimulatedAnnealingSearch(counterValue, new Counter(List("+1")), frozen).toOption must beSome(0)
    }
    "return the initial state when the schedule has no time steps" in {
      val none = BasicSchedule.schedule(BasicSchedule.ScheduleParams(k = 20, lam = 0.045d, limit = 0))
      SimulatedAnnealingSearch(counterValue, new Counter(List("+1")), none).toOption must beSome(0)
    }
    "return the initial state of a problem without moves" in {
      SimulatedAnnealingSearch(counterValue, new Counter(Nil)).toOption must beSome(0)
    }
  }

  "The genetic algorithm" should {
    "return the only individual of a population that is already fit enough" in {
      val population = NonEmptySet(Set("aaaa")).toOption.get
      geneticAlgorithm(population, (_: String) => Fitness(1.0d))(_ == "aaaa", 1.second, reproduce1, Probability(0.0d), mutate) must_==
        "aaaa"
    }
    "return an individual of the first generation when there is no time" in {
      val population = NonEmptySet(Set("aa", "bb")).toOption.get
      val result =
        geneticAlgorithm(population, (_: String) => Fitness(0.0d))(_ => false, 0.millis, reproduce1, Probability(0.0d), mutate)
      Set("aa", "bb", "ab", "ba") must contain(result)
    }
    "keep a population of one individual of a single gene" in {
      val population = NonEmptySet(Set("a")).toOption.get
      geneticAlgorithm(population, (_: String) => Fitness(1.0d))(_ => true, 1.second, reproduce1, Probability(0.0d), mutate) must_==
        "a"
    }
  }
}
