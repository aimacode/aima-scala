package aima.core.planning

import aima.core.logic.fol.Constant
import org.specs2.mutable.Specification

/** The edge cases of planning: a goal that already holds, which every planner solves with the empty plan, a goal on
  * fluents that no action can reach, which every planner fails on, no plan steps for SATPLAN and the CSP planner,
  * high-level actions without refinements, and job-shop problems without jobs or with a single action.
  *
  * @author Donato Meoli
  */
class PlanningEdgeCasesSpec extends Specification {
  import PlanningProblems._

  private val (c1, c2, sfo)                  = (Constant("C1"), Constant("C2"), Constant("SFO"))
  private val (spare, trunk, flat)           = (Constant("Spare"), Constant("Trunk"), Constant("Flat"))
  private val (blockA, table)                = (Constant("A"), Constant("Table"))
  private val cake                           = Constant("Cake")

  // the goals that hold in the initial states, and the goals on fluents that no action reaches: a cargo at a cargo,
  // a tire on a tire, a block on itself, and the cake neither had nor eaten
  private val solved: List[PlanningProblem] = List(
    airCargo.copy(goal = List(pos("At", c1, sfo))),
    spareTire.copy(goal = List(pos("At", spare, trunk))),
    blocksWorld.copy(goal = List(pos("On", blockA, table))),
    haveCakeAndEatCakeToo.copy(goal = List(pos("Have", cake)))
  )
  private val unreachable: List[PlanningProblem] = List(
    airCargo.copy(goal = List(pos("At", c1, c2))),
    spareTire.copy(goal = List(pos("At", spare, flat))),
    blocksWorld.copy(goal = List(pos("On", blockA, blockA))),
    haveCakeAndEatCakeToo.copy(goal = List(neg("Have", cake), neg("Eaten", cake)))
  )

  /** Every planner on a problem, with at most two steps for SATPLAN and the CSP planner. */
  private def plans(p: PlanningProblem): List[Option[List[Action]]] = List(
    ForwardPlanner(p),
    ForwardPlan.search(p),
    BackwardPlan.search(p),
    GraphPlan.plan(p),
    PartialOrderPlanner(p),
    SATPlan(p, 2),
    CSPlan(p, 2)
  )

  "The planners" should {
    "return the empty plan when the goal holds in the initial state" in {
      solved.flatMap(plans).distinct must_== List(Some(List.empty[Action]))
    }
    "fail when no action can reach the goal" in {
      unreachable.flatMap(plans).distinct must_== List(None)
    }
  }

  "SATPLAN and the CSP planner with no plan steps" should {
    "solve a problem whose goal already holds" in {
      (SATPlan(solved(1), 0) must beSome(List.empty[Action])) and (CSPlan(solved(1), 0) must beSome(List.empty[Action]))
    }
    "fail on a problem that needs a step" in {
      (SATPlan(spareTire, 0) must beNone) and (CSPlan(spareTire, 0) must beNone)
    }
  }

  "The planning heuristics" should {
    "be 0 when the goal holds in the initial state" in {
      val p      = solved(1)
      val start  = p.literals(p.initial)
      val levels = RelaxedPlanning.levels(p, start)
      (RelaxedPlanning.maxLevel(levels, p.goal) must_== 0.0) and (RelaxedPlanning.levelSum(levels, p.goal) must_== 0.0) and
        (RelaxedPlanning.ignorePreconditions(start, p.goal) must_== 0.0)
    }
  }

  "Linearizing the levels of a plan" should {
    "give the empty plan without levels" in {
      GraphPlan.linearize(spareTire, Nil) must beSome(List.empty[Action])
    }
  }

  "The refinements of high-level actions" should {
    import GoToSFO._
    "be none in an empty library, and for an action that the library does not know" in {
      (Hierarchy(Nil).refinements(go, withCar) must beEmpty) and
        (Hierarchy(library).refinements(HighLevelAction("Swim", List(Home, SFO)), withCar) must beEmpty)
    }
    "leave hierarchical search without a plan for an action that the library does not know" in {
      HierarchicalSearch(problem(withCar, at(HNL)), Hierarchy(library), List(HighLevelAction("Swim"))) must beNone
    }
    "give the empty plan from the empty initial plan when the goal already holds" in {
      (HierarchicalSearch(problem(withCar, at(Home)), Hierarchy(library), Nil) must beSome(List.empty[Action])) and
        (AngelicSearch(problem(withCar, at(Home)), hierarchy, Nil) must beSome(List.empty[Action]))
    }
  }

  "A job-shop scheduling problem" should {
    "have no critical path and an empty schedule without jobs" in {
      val empty = JobShopSchedulingProblem(Nil, Map.empty)
      (empty.criticalPathLength must_== 0) and (empty.makespan(Map.empty) must_== 0) and
        (empty.isFeasible(Map.empty) must beTrue)
    }
    "have the only action of a single job as its critical path, without slack" in {
      val one = JobShopSchedulingProblem(List(List(ScheduledAction("Cut", 5))), Map.empty)
      (one.criticalPathLength must_== 5) and (one.slack must_== Map("Cut" -> 0)) and
        (one.isFeasible(Map("Cut" -> 0)) must beTrue) and (one.makespan(Map("Cut" -> 0)) must_== 5)
    }
  }

  "The doubles tennis problem" should {
    val returned = atom("Returned", DoublesTennis.ball)
    "be solved by the empty plan when the ball is returned and B is at the net" in {
      // the third problem is the disjunct of B at the right net, where B starts
      ForwardPlanner(DoublesTennis.problems(2).copy(initial = DoublesTennis.initial + returned)) must
        beSome(List.empty[Action])
    }
    "have no plan when the ball is not approaching any baseline" in {
      val noBall = DoublesTennis.initial - atom("Approaching", DoublesTennis.ball, Constant("RightBaseline"))
      DoublesTennis.problems.map(p => ForwardPlanner(p.copy(initial = noBall))).distinct must_== List(None)
    }
  }
}
