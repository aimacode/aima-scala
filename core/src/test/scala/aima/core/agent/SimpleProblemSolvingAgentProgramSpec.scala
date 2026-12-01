package aima.core.agent

import aima.core.search.StateNode
import aima.core.search.problems.Romania._
import aima.core.search.uninformed.BreadthFirstSearch
import org.specs2.mutable.Specification

import scala.reflect.ClassTag

/**
 * @author Donato Meoli
 */
class SimpleProblemSolvingAgentProgramSpec extends Specification {

  object bfs extends BreadthFirstSearch[RomaniaState, RomaniaAction] {
    override implicit val sCT: ClassTag[RomaniaState]                           = sCTag
    override implicit val aCT: ClassTag[RomaniaAction]                          = aCTag
    override implicit val nCT: ClassTag[StateNode[RomaniaState, RomaniaAction]] = snCTag
  }

  /** An agent in Arad that wants to go to Bucharest, perceives the city it is in and counts its searches. */
  class ToBucharest
      extends SimpleProblemSolvingAgentProgram[RomaniaState, RomaniaAction, RomaniaState, RomaniaState, RomaniaRoadProblem] {
    var searches: Int = 0

    def initialState: RomaniaState = In(Arad)
    def noAction: RomaniaAction    = NoAction

    def updateState(state: RomaniaState, percept: RomaniaState): RomaniaState = percept
    def formulateGoal(state: RomaniaState): RomaniaState                      = In(Bucharest)
    def formulateProblem(state: RomaniaState, goal: RomaniaState): RomaniaRoadProblem =
      new RomaniaRoadProblem(state, goal)
    def search(problem: RomaniaRoadProblem): List[RomaniaAction] = {
      searches += 1
      bfs.search(problem, NoAction).getOrElse(Nil)
    }
  }

  "the agent must formulate the problem, search once and follow the plan, then do nothing at the goal" in {
    val agent   = new ToBucharest
    val actions = List(In(Arad), In(Sibiu), In(Fagaras), In(Bucharest)).map(agent.agentFunction)
    (actions must_== List(GoTo(Sibiu), GoTo(Fagaras), GoTo(Bucharest), NoAction)) and (agent.searches must_== 2)
  }
}
