package aima.core.search.uninformed

import aima.core.search.Problem
import aima.core.search.problems.Romania._
import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class BidirectionalSearchSpec extends Specification {

  /** The integers from 0 to 9, where an action adds 1 or 2, and its backward problem, which subtracts them. */
  final class Counting(val initialState: Int, goal: Int, sign: Int) extends Problem[Int, Int] {
    def actions(state: Int): List[Int]                         = List(1, 2).filter(d => state + sign * d >= 0 && state + sign * d <= 9)
    def result(state: Int, action: Int): Int                   = state + sign * action
    def isGoalState(state: Int): Boolean                       = state == goal
    def stepCost(state: Int, action: Int, childPrime: Int): Int = 1
  }

  "going from Arad to Arad must return no actions" in {
    BidirectionalSearch.search(new RomaniaRoadProblem(In(Arad), In(Arad)), new RomaniaRoadProblem(In(Arad), In(Arad))) must_==
      Some(List.empty[RomaniaAction])
  }

  "the searches from Arad and from Bucharest must meet in Fagaras" in {
    BidirectionalSearch.search(
      new RomaniaRoadProblem(In(Arad), In(Bucharest)),
      new RomaniaRoadProblem(In(Bucharest), In(Arad))
    ) must_== Some(List(GoTo(Sibiu), GoTo(Fagaras), GoTo(Bucharest)))
  }

  "the forward actions must be found back for the backward half of the path" in {
    BidirectionalSearch.search(new Counting(0, 7, 1), new Counting(7, 0, -1)) must_== Some(List(2, 2, 2, 1))
  }

  "an unreachable goal must give a failure" in {
    BidirectionalSearch.search(new Counting(0, 7, 1), new Counting(7, 0, 1)) must_== None
  }
}
