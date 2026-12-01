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

  /** An agent in Arad that wants to go to Bucharest, perceives the city it is in, counts its searches and keeps
    * their results, so that the empty plan at the goal is told apart from the failure of a search.
    */
  class ToBucharest
      extends SimpleProblemSolvingAgentProgram[RomaniaState, RomaniaAction, RomaniaState, RomaniaState, RomaniaRoadProblem] {
    var searches: Int                               = 0
    var results: List[Option[List[RomaniaAction]]] = Nil

    def initialState: RomaniaState = In(Arad)
    def noAction: RomaniaAction    = NoAction

    def updateState(state: RomaniaState, percept: RomaniaState): RomaniaState = percept
    def formulateGoal(state: RomaniaState): RomaniaState                      = In(Bucharest)
    def formulateProblem(state: RomaniaState, goal: RomaniaState): RomaniaRoadProblem =
      new RomaniaRoadProblem(state, goal)
    def search(problem: RomaniaRoadProblem): List[RomaniaAction] = {
      searches += 1
      val result = bfs.search(problem, NoAction)
      results = results :+ result
      result.getOrElse(Nil)
    }
  }

  "the agent must formulate the problem, search once and follow the plan, then do nothing at the goal" in {
    val agent   = new ToBucharest
    val actions = List(In(Arad), In(Sibiu), In(Fagaras), In(Bucharest)).map(agent.agentFunction)
    (actions must_== List(GoTo(Sibiu), GoTo(Fagaras), GoTo(Bucharest), NoAction)) and (agent.searches must_== 2) and
      (agent.results.last must beSome(List.empty[RomaniaAction]))
  }

  "the agent must do nothing when the search for a plan fails" in {
    val agent = new ToBucharest {
      override def formulateProblem(state: RomaniaState, goal: RomaniaState): RomaniaRoadProblem =
        new RomaniaRoadProblem(state, goal) {
          override def actions(state: RomaniaState): List[RomaniaAction] = Nil
        }
    }
    (agent.agentFunction(In(Arad)) must_== NoAction) and (agent.results must_== List(None))
  }
}
