package aima.core.exercises

import aima.core.search.Problem
import aima.core.search.contingency.ErraticVacuumWorld
import aima.core.search.contingency.ErraticVacuumWorld.{Clean, VacuumState}
import aima.core.search.local.SimulatedAnnealingSearch.BasicSchedule
import aima.core.search.local.{HillClimbing, LocalBeamSearch, RandomRestartHillClimbing, SimulatedAnnealingSearch}
import aima.core.search.problems.PeakFindingProblem
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.{Random, Success}

/**
 * Tests of the exercises of chapter 4 (Beyond Classical Search) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises04Spec extends Specification {
  import Exercises04Spec._

  // 4-Beyond-Classical-Search/ex_1
  "ch04_ex1: local beam search with k = 1 is hill climbing, and annealing at zero temperature never goes downhill" in {
    val random = new Random(1L)
    val grid   = List.fill(6)(List.fill(6)(random.nextInt(50)))
    val starts = for { x <- (0 until 6).toList; y <- (0 until 6).toList } yield (x, y)
    starts.forall { start =>
      val problem = PeakFindingProblem(start, grid)
      LocalBeamSearch(problem.value)(problem, k = 1) == HillClimbing(problem.value)(problem)
    } must beTrue
    val frozen = BasicSchedule.schedule(BasicSchedule.ScheduleParams(k = 0, lam = 0.045, limit = 200))
    starts.forall { start =>
      val problem = PeakFindingProblem(start, grid)
      SimulatedAnnealingSearch((s: (Int, Int)) => problem.value(s), problem, frozen) match {
        case Success(state) => problem.value(state) >= problem.value(start)
        case _              => false
      }
    } must beTrue
  }

  // 4-Beyond-Classical-Search/ex_4
  "ch04_ex4: hill climbing on 8 queens stops at a local maximum, and random restarts reach a solution" in {
    val random  = new Random(4L)
    val problem = new CompleteStateQueens(randomQueens(random))
    val local   = HillClimbing(problem.value)(problem)
    successors(problem, local).forall(s => problem.value(s) <= problem.value(local)) must beTrue
    val solved = RandomRestartHillClimbing(problem.value)(problem, randomQueens, new Random(44L), restarts = 200)
    attackingPairs(solved) must beEqualTo(0)
  }

  // 4-Beyond-Classical-Search/ex_3
  "ch04_ex3: hill climbing on random 6-city tours returns a tour at least as long as the optimum" in {
    val random = new Random(3L)
    List.fill(4) {
      val points    = Vector.fill(6)((random.nextInt(100), random.nextInt(100)))
      val distances = points.map(p => points.map(q => math.hypot((p._1 - q._1).toDouble, (p._2 - q._2).toDouble)))
      val problem   = new TourSwaps(distances, random.shuffle((0 until 6).toVector))
      val climbed   = HillClimbing(problem.value)(problem)
      val optimum   = (1 until 6).toVector.permutations.map(p => problem.length(0 +: p)).min
      climbed.sorted == (0 until 6).toVector && problem.length(climbed) >= optimum - 1e-9
    }.forall(identity) must beTrue
  }

  // 4-Beyond-Classical-Search/ex_10
  "ch04_ex10: the sensorless erratic vacuum world from all 8 states reaches no goal belief" in {
    val beliefs = reachableBeliefs(ErraticVacuumWorld.states.values.toSet)
    beliefs.size must beGreaterThan(1)
    beliefs.exists(_.forall(goal)) must beFalse
  }

  // 4-Beyond-Classical-Search/ex_11
  "ch04_ex11: the sensorless erratic vacuum world from the states 1, 3, 5 and 7 reaches no goal belief" in {
    val beliefs = reachableBeliefs(Set(1, 3, 5, 7).map(ErraticVacuumWorld.states))
    beliefs.size must beGreaterThan(1)
    beliefs.exists(_.forall(goal)) must beFalse
  }
}

object Exercises04Spec {

  /** The complete-state formulation of n queens: the row of the queen of each column; a move changes one row. */
  final class CompleteStateQueens(val initialState: Vector[Int]) extends Problem[Vector[Int], (Int, Int)] {
    val n: Int                                   = initialState.size
    def isGoalState(state: Vector[Int]): Boolean = attackingPairs(state) == 0
    def actions(state: Vector[Int]): List[(Int, Int)] =
      for { column <- (0 until n).toList; row <- (0 until n).toList if row != state(column) } yield (column, row)
    def result(state: Vector[Int], action: (Int, Int)): Vector[Int]                    = state.updated(action._1, action._2)
    def stepCost(state: Vector[Int], action: (Int, Int), childPrime: Vector[Int]): Int = 1
    def value(state: Vector[Int]): Double                                             = -attackingPairs(state).toDouble
  }

  def attackingPairs(state: Vector[Int]): Int =
    (for {
      i <- state.indices
      j <- (i + 1) until state.size
      if state(i) == state(j) || math.abs(state(i) - state(j)) == j - i
    } yield (i, j)).size

  def randomQueens(random: Random): Vector[Int] = Vector.fill(8)(random.nextInt(8))

  def successors[S, A](problem: Problem[S, A], state: S): List[S] = problem.actions(state).map(problem.result(state, _))

  /** Tours of the cities as permutations starting anywhere; an action swaps two positions. */
  final class TourSwaps(distances: Vector[Vector[Double]], val initialState: Vector[Int])
      extends Problem[Vector[Int], (Int, Int)] {
    def isGoalState(state: Vector[Int]): Boolean = false
    def actions(state: Vector[Int]): List[(Int, Int)] =
      for { i <- state.indices.toList; j <- state.indices.toList if i < j } yield (i, j)
    def result(state: Vector[Int], action: (Int, Int)): Vector[Int] =
      state.updated(action._1, state(action._2)).updated(action._2, state(action._1))
    def stepCost(state: Vector[Int], action: (Int, Int), childPrime: Vector[Int]): Int = 1
    def length(tour: Vector[Int]): Double =
      tour.indices.map(i => distances(tour(i))(tour((i + 1) % tour.size))).sum
    def value(tour: Vector[Int]): Double = -length(tour)
  }

  def goal(state: VacuumState): Boolean = state.a == Clean && state.b == Clean

  /** The belief states reachable from a belief by the sensorless predictions of the erratic vacuum world. */
  def reachableBeliefs(initial: Set[VacuumState]): Set[Set[VacuumState]] = {
    @scala.annotation.tailrec
    def loop(frontier: List[Set[VacuumState]], reached: Set[Set[VacuumState]]): Set[Set[VacuumState]] =
      frontier match {
        case Nil => reached
        case belief :: rest =>
          val next = ErraticVacuumWorld.allActions
            .map(action => belief.flatMap(ErraticVacuumWorld.results(_, action)))
            .filterNot(reached.contains)
            .distinct
          loop(rest ++ next, reached ++ next)
      }
    loop(List(initial), Set(initial))
  }
}
