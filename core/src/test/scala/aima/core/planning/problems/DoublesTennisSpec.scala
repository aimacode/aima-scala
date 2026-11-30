package aima.core.planning.problems

import aima.core.planning.problems.DoublesTennis._
import org.specs2.mutable.Specification

class DoublesTennisSpec extends Specification {

  "The doubles tennis problem" should {
    "not start in a goal state, since the ball is not returned" in {
      isGoal(initialState) must beFalse
    }
    "let nobody hit the ball at first, since it approaches the right baseline where nobody is" in {
      actors.flatMap(actions(initialState, _)).filter(_.name == "Hit") must beEmpty
    }
    "let A go from the left baseline to the 3 other locations, or do nothing" in {
      actions(initialState, "A").map(_.toString) must beEqualTo(
        List("NoOp(A)", "Go(A, RightBaseline)", "Go(A, LeftNet)", "Go(A, RightNet)")
      )
    }
    "be solved by the joint plan of the book: A goes to the right baseline and hits, B stays at the net" in {
      isSolution(plan1) must beTrue
    }
    "not be solved if B, at the net, tries to hit the ball" in {
      isSolution(List(List(noOp("A"), hit("B", "RightBaseline")))) must beFalse
    }
    "have a shortest joint plan of 2 steps" in {
      shortestPlan(3) must beLike {
        case Some(plan) =>
          plan.size must beEqualTo(2)
          isSolution(plan) must beTrue
      }
    }
  }
}
