package aima.core.planning

import org.specs2.mutable.Specification

/**
  * Partial-order planning (section 10.4.4), ported from aima-python's test_planning.py.
  *
  * @author Donato Meoli
  */
class PartialOrderPlannerSpec extends Specification {
  import PartialOrderPlanner._
  import PlanningProblems._

  private val edges = Set("a" -> "b", "a" -> "c", "b" -> "c", "b" -> "d", "d" -> "e", "e" -> "c")

  "the orderings" should {
    "follow the transitive closure" in {
      (precedes(edges, "a", "e"), precedes(edges, "e", "a"), precedes(edges, "c", "d")) must_== ((true, false, false))
    }
    "refuse an ordering that makes a cycle" in {
      addOrdering(edges, "e", "b") must beNone
    }
    "accept the orderings that keep them acyclic" in {
      addOrdering(edges, "b", "e").flatMap(addOrdering(_, "a", "e")) must_==
        Some(edges + ("b" -> "e") + ("a" -> "e"))
    }
  }

  "the partial-order planner" should {
    "leave the two feet unordered in the socks and shoes problem" in {
      val plan = PartialOrderPlanner.plan(socksAndShoes, 10).get
      val ids  = plan.steps.collect { case (id, POPStep(_, _, Some(a))) => a.toString -> id }
      (
        plan.steps.size,
        plan.open,
        precedes(plan.orderings, ids("LeftSock"), ids("LeftShoe")),
        precedes(plan.orderings, ids("RightSock"), ids("RightShoe")),
        precedes(plan.orderings, ids("LeftSock"), ids("RightSock")) ||
          precedes(plan.orderings, ids("RightSock"), ids("LeftSock")),
        precedes(plan.orderings, ids("LeftShoe"), ids("RightShoe")) ||
          precedes(plan.orderings, ids("RightShoe"), ids("LeftShoe"))
      ) must_== ((6, Nil, true, true, false, false))
    }
    "order Eat before Bake in the cake problem" in {
      PartialOrderPlanner(haveCakeAndEatCakeToo).map(_.map(_.toString)) must beSome(List("Eat(Cake)", "Bake(Cake)"))
    }
    "solve the Sussman anomaly with the three steps of figure 10.3" in {
      PartialOrderPlanner(blocksWorld).map(_.map(_.toString)) must
        beSome(List("MoveToTable(C, A)", "Move(B, Table, C)", "Move(A, Table, B)"))
    }
    "leave no threatened causal link" in {
      val plan = PartialOrderPlanner.plan(spareTire, 10).get
      threat(plan.steps, plan.orderings, plan.links) must beNone
    }
    "give plans of as few steps as possible that solve the standard problems" in {
      val problems =
        List(spareTire, socksAndShoes, haveCakeAndEatCakeToo, blocksWorld, airCargo, shopping, simpleBlocksWorld)
      problems.map(p => PartialOrderPlanner(p).map(plan => (p.isSolution(plan), plan.size))) must_==
        List(3, 4, 2, 3, 6, 5, 3).map(n => Some((true, n)))
    }
  }
}
