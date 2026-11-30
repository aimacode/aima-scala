package aima.core.planning

import org.specs2.mutable.Specification

/**
  * Planning as constraint satisfaction (section 10.4.3), ported from aima-python's test_planning.py.
  *
  * @author Donato Meoli
  */
class CSPlanSpec extends Specification {
  import PlanningProblems._

  private def names(plan: Option[List[Action]]): Option[List[String]] = plan.map(_.map(_.toString))

  "CSPlan" should {
    "remove both tires, then put on the spare" in {
      val plan = CSPlan(spareTire, 3)
      (plan.map(spareTire.isSolution), names(plan).map(_.toSet)) must_==
        ((Some(true), Some(Set("Remove(Flat, Axle)", "Remove(Spare, Trunk)", "PutOn(Spare, Axle)"))))
    }
    "find no plan of the spare tire problem in two steps" in {
      CSPlan(spareTire, 2) must beNone
    }
    "eat the cake, then bake one" in {
      names(CSPlan(haveCakeAndEatCakeToo, 2)) must beSome(List("Eat(Cake)", "Bake(Cake)"))
    }
    "solve the Sussman anomaly" in {
      names(CSPlan(blocksWorld, 3)) must beSome(List("MoveToTable(C, A)", "Move(B, Table, C)", "Move(A, Table, B)"))
    }
    "solve the simple blocks world" in {
      names(CSPlan(simpleBlocksWorld, 3)) must beSome(List("ToTable(A, B)", "FromTable(B, A)", "FromTable(C, B)"))
    }
    "solve the socks and shoes and the shopping problems with shortest plans" in {
      List(socksAndShoes, shopping).map(p => CSPlan(p, 5).map(plan => (p.isSolution(plan), plan.size))) must_==
        List(Some((true, 4)), Some((true, 5)))
    }
    "return the empty plan when the goal holds in the initial state" in {
      CSPlan(spareTire.copy(goal = Nil), 3) must beSome(List.empty[Action])
    }
  }
}
