package aima.core.environment.vacuum

import org.specs2.mutable.Specification
import org.specs2.specification.Scope

import scala.util.Random

/**
  * @author Shawn Garner
  */
class TableDrivenVacuumAgentSpec extends Specification {

  "first level dirty sucks" in new context {
    invokeAgent(List(LocationAPercept, DirtyPercept)) must_== List(NoAction, Suck)
  }

  "first level A and Clean moves Right" in new context {
    invokeAgent(List(LocationAPercept, CleanPercept)) must_== List(NoAction, RightMoveAction)
  }

  "first level B and Clean moves Left" in new context {
    invokeAgent(List(LocationBPercept, CleanPercept)) must_== List(NoAction, LeftMoveAction)
  }

  "second level dirty sucks" in new context {
    val givenPercepts   = List.fill(2)(LocationAPercept) ++ List(LocationAPercept, DirtyPercept)
    val expectedActions = List.fill(2)(NoAction) ++ List(NoAction, Suck)
    invokeAgent(givenPercepts) must_== expectedActions
  }

  "second level A and Clean moves Right" in new context {
    val givenPercepts   = List.fill(2)(LocationAPercept) ++ List(LocationAPercept, CleanPercept)
    val expectedActions = List.fill(2)(NoAction) ++ List(NoAction, RightMoveAction)
    invokeAgent(givenPercepts) must_== expectedActions
  }

  "second level B and Clean moves Left" in new context {
    val givenPercepts   = List.fill(2)(LocationAPercept) ++ List(LocationBPercept, CleanPercept)
    val expectedActions = List.fill(2)(NoAction) ++ List(NoAction, LeftMoveAction)
    invokeAgent(givenPercepts) must_== expectedActions
  }

  "fourth level dirty sucks" in new context {
    val givenPercepts   = List.fill(6)(LocationAPercept) ++ List(LocationAPercept, DirtyPercept)
    val expectedActions = List.fill(6)(NoAction) ++ List(NoAction, Suck)
    invokeAgent(givenPercepts) must_== expectedActions
  }

  "fourth level A and Clean moves Right" in new context {
    val givenPercepts   = List.fill(6)(LocationAPercept) ++ List(LocationAPercept, CleanPercept)
    val expectedActions = List.fill(6)(NoAction) ++ List(NoAction, RightMoveAction)
    invokeAgent(givenPercepts) must_== expectedActions
  }

  "fourth level B and Clean moves Left" in new context {
    val givenPercepts   = List.fill(6)(LocationAPercept) ++ List(LocationBPercept, CleanPercept)
    val expectedActions = List.fill(6)(NoAction) ++ List(NoAction, LeftMoveAction)
    invokeAgent(givenPercepts) must_== expectedActions
  }

  "a dirty square after more percepts than the table holds is out of its range, so the action is NoAction" in
    new context {
      // within the table, the same last two percepts make the agent suck (see the fourth level above)
      val givenPercepts   = List.fill(8)(LocationAPercept) ++ List(LocationAPercept, DirtyPercept)
      val expectedActions = List.fill(10)(NoAction)
      invokeAgent(givenPercepts) must_== expectedActions
    }

  "in a world already clean the agent never sucks, and only moves" in new context {
    invokeAgent(List(LocationAPercept, CleanPercept, LocationBPercept, CleanPercept)) must_==
      List(NoAction, RightMoveAction, NoAction, LeftMoveAction)
  }

  "table driven agent must persist all percepts" in new context {
    val rnd = new Random()
    val randomPerceptStream: LazyList[VacuumPercept] = LazyList.continually {
      val selector = rnd.nextInt(3)
      if (selector == 0)
        LocationPercept.randomValue
      else
        DirtPercept.randomValue
    }

    val givenPercepts = randomPerceptStream.take(100).toList

    invokeAgent(givenPercepts)

    agent.percepts.toList must_== givenPercepts
  }

  trait context extends Scope {
    val agent = new TableDrivenVacuumAgentProgram
    def invokeAgent(percepts: List[VacuumPercept]): List[VacuumAction] = {
      percepts.map(agent.agentFunction)
    }
  }
}
