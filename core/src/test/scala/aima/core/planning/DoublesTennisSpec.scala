package aima.core.planning

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class DoublesTennisSpec extends Specification {
  "The doubles tennis problem" should {
    "ground Go for each actor and pair of distinct locations, Hit only at the right baseline, and NoOp" in {
      DoublesTennis.groundActions.groupBy(_.name).map { case (n, as) => n -> as.size } must_==
        Map("Go" -> 24, "Hit" -> 2, "NoOp" -> 2)
    }
    "not start in a goal state, since the ball is not returned" in {
      DoublesTennis.isGoal(DoublesTennis.initial) must beFalse
    }
    "be solved by the joint plan of the book: A goes to the right baseline and hits, B stays at the net" in {
      DoublesTennis.plan1.map(DoublesTennis.isJointSolution) must beSome(true)
    }
    "not be solved if B, at the net, tries to hit the ball" in {
      val plan = for {
        noOpA <- DoublesTennis.action("NoOp", "A")
        hitB  <- DoublesTennis.action("Hit", "B", "Ball", "RightBaseline")
      } yield List(List(noOpA, hitB))
      plan.map(DoublesTennis.isJointSolution) must beSome(false)
    }
    "be solved by the sequence of the actions of A in the joint plan" in {
      DoublesTennis.plan1.map(p => DoublesTennis.isSolution(p.map(_.head))) must beSome(true)
    }
    "have a shortest plan of 2 actions, found by forward search: A goes to the right baseline and hits" in {
      DoublesTennis.shortestPlan.map(_.map(_.toString)) must beSome(List("Go(A, RightBaseline, LeftBaseline)", "Hit(A, Ball, RightBaseline)"))
    }
  }
}
