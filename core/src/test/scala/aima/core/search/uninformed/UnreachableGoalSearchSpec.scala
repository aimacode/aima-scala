package aima.core.search.uninformed

import aima.core.search.StateNode
import aima.core.search.problems.Romania._
import org.specs2.mutable.Specification
import org.specs2.specification.Scope

import scala.reflect.ClassTag

/**
 * Failure and an empty solution are different results.
 *
 * @author Donato Meoli
 */
class UnreachableGoalSearchSpec extends Specification {

  // Romania without any road out of Arad
  class IsolatedArad(goal: RomaniaState) extends RomaniaRoadProblem(In(Arad), goal) {
    override def actions(state: RomaniaState): List[RomaniaAction] = Nil
  }

  trait bfs extends Scope with BreadthFirstSearch[RomaniaState, RomaniaAction] {
    override implicit val sCT: ClassTag[RomaniaState]                           = sCTag
    override implicit val aCT: ClassTag[RomaniaAction]                          = aCTag
    override implicit val nCT: ClassTag[StateNode[RomaniaState, RomaniaAction]] = snCTag
  }

  "breadth-first search to an unreachable city" should {
    "fail" in new bfs {
      search(new IsolatedArad(In(Bucharest)), NoAction) must beNone
    }
    "still find the empty solution when already at the goal" in new bfs {
      search(new IsolatedArad(In(Arad)), NoAction) must beSome(List.empty[RomaniaAction])
    }
  }
}
