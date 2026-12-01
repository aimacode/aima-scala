package aima.core.planning

import aima.core.logic.fol.Constant
import org.specs2.mutable.Specification

/**
  * Forward and backward state-space search for planning with the heuristics of relaxed problems (sections 10.2.1
  * to 10.2.3 and 10.3.1), ported from aima-python's test_planning.py.
  *
  * @author Donato Meoli
  */
class StateSpacePlanningSpec extends Specification {
  import PlanningProblems._

  private val problems =
    List(spareTire, haveCakeAndEatCakeToo, airCargo, blocksWorld, simpleBlocksWorld, shopping, socksAndShoes)

  /** The lengths of the shortest plans of the problems. */
  private val lengths = List(3, 2, 6, 3, 3, 5, 4)

  "the relaxed planning graph" should {
    "give the levels of the cake problem, ignoring the delete lists" in {
      val cake = Constant("Cake")
      val (have, eaten) = (Literal(atom("Have", cake)), Literal(atom("Eaten", cake)))
      val p             = haveCakeAndEatCakeToo
      RelaxedPlanning.levels(p, p.literals(p.initial)) must_== Map(have -> 0, !eaten -> 0, !have -> 1, eaten -> 1)
    }
    "give the max-level, level-sum and ignore-preconditions heuristics" in {
      val spare = RelaxedPlanning.levels(spareTire, spareTire.literals(spareTire.initial))
      val cake  = RelaxedPlanning.levels(haveCakeAndEatCakeToo, haveCakeAndEatCakeToo.literals(Set.empty))
      (
        RelaxedPlanning.maxLevel(spare, spareTire.fluentGoal),
        RelaxedPlanning.ignorePreconditions(spareTire.literals(spareTire.initial), spareTire.fluentGoal),
        RelaxedPlanning.levelSum(cake, haveCakeAndEatCakeToo.fluentGoal),
        RelaxedPlanning.maxLevel(spare, haveCakeAndEatCakeToo.fluentGoal)
      ) must_== ((2.0, 1.0, 3.0, Double.PositiveInfinity))
    }
  }

  "forward state-space search" should {
    "find the plan of figure 10.3 for the Sussman anomaly" in {
      ForwardPlan.search(blocksWorld).map(_.map(_.toString)) must
        beSome(List("MoveToTable(C, A)", "Move(B, Table, C)", "Move(A, Table, B)"))
    }
    "find shortest plans that solve the problems" in {
      problems.map(p => ForwardPlan.search(p).map(plan => (p.isSolution(plan), plan.size))) must_==
        lengths.map(n => Some((true, n)))
    }
    "give the same lengths as breadth-first search" in {
      problems.map(p => ForwardPlan.search(p).map(_.size)) must_== problems.map(p => ForwardPlanner(p).map(_.size))
    }
  }

  "backward state-space search" should {
    "regress the goal of the spare tire problem through PutOn(Spare, Axle)" in {
      val backward = new BackwardPlan(spareTire)
      val putOn    = spareTire.groundActions.find(_.toString == "PutOn(Spare, Axle)").get
      (backward.actions(backward.initialState).map(_.toString), backward.result(backward.initialState, putOn)) must_==
        ((List("PutOn(Spare, Axle)"), spareTire.fluentPrecond(putOn).toSet))
    }
    "find the plan of figure 10.3 for the Sussman anomaly" in {
      BackwardPlan.search(blocksWorld).map(_.map(_.toString)) must
        beSome(List("MoveToTable(C, A)", "Move(B, Table, C)", "Move(A, Table, B)"))
    }
    "find shortest plans that solve the problems" in {
      problems.map(p => BackwardPlan.search(p).map(plan => (p.isSolution(plan), plan.size))) must_==
        lengths.map(n => Some((true, n)))
    }
  }

  "the edge cases of forward planning" should {
    "return the empty plan when the goal holds in the initial state" in {
      val solved = threeBlockTower.copy(goal = List(pos("On", Constant("C"), Constant("A"))))
      ForwardPlanner(solved) must beSome(List.empty[Action])
    }
    "fail when no action can reach the goal" in {
      val impossible = threeBlockTower.copy(goal = List(pos("On", Constant("A"), Constant("A"))))
      ForwardPlanner(impossible) must beNone
    }
  }
}
