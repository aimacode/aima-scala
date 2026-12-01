package aima.core.search.problems

import aima.core.agent.basic.{LRTAStarAgent, LRTAStarAgentState}
import aima.core.search.problems.{OneDimensionalStateSpace => D}
import org.specs2.mutable.Specification

import scala.annotation.tailrec

/**
 * @author Donato Meoli
 */
class OneDimensionalStateSpaceSpec extends Specification {

  def lrtaActions(start: Int, goal: Int, maxSteps: Int): List[D.OneDimAction] = {
    val agent =
      new LRTAStarAgent[Int, D.OneDimAction, Int](identity, new D.OneDimensionalProblem(goal), D.leastCosts, D.Stop)
    @tailrec def walk(
        state: Int,
        agentState: LRTAStarAgentState[D.OneDimAction, Int],
        acc: List[D.OneDimAction],
        steps: Int
    ): List[D.OneDimAction] = {
      val (action, updated) = agent.agentFunction(state, agentState)
      if (action == D.Stop || steps >= maxSteps) (action :: acc).reverse
      else walk(D.result(state, action), updated, action :: acc, steps + 1)
    }
    walk(start, LRTAStarAgentState[D.OneDimAction, Int], Nil, 0)
  }

  "the six states must be in a row, the ends with a single move" in {
    (D.transitions(1) must_== List(D.GoRight -> 2)) and
      (D.transitions(3) must_== List(D.GoRight -> 4, D.GoLeft -> 2)) and
      (D.transitions(6) must_== List(D.GoLeft -> 5)) and
      (D.result(4, D.GoLeft) must_== 3) and
      (D.leastCosts(3) must_== 2.0)
  }

  "LRTA* must go right from state 3 to state 5, the unknown outcomes being estimated by h" in {
    lrtaActions(3, 5, 20) must_== List(D.GoRight, D.GoRight, D.Stop)
  }

  "LRTA* must reach every goal from every state, escaping the local minimum of states 3 and 4" in {
    val runs = for { start <- D.states; goal <- D.states } yield lrtaActions(start, goal, 1000)
    runs.forall(_.lastOption.contains(D.Stop)) must beTrue
  }
}
