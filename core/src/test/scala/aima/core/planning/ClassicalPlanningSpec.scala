package aima.core.planning

import aima.core.logic.fol.Constant
import org.specs2.mutable.Specification

/**
  * The air cargo, spare tire and blocks world problems of section 10.1, solved by forward search and by SATPLAN.
  *
  * @author Donato Meoli
  */
class ClassicalPlanningSpec extends Specification {
  import PlanningProblems._

  private def names(plan: Option[List[Action]]): Option[List[String]] = plan.map(_.map(_.toString))

  "the ground actions" should {
    "bind the variables of a schema to distinct objects that satisfy the static preconditions" in {
      airCargo.groundActions.groupBy(_.name).map { case (n, as) => n -> as.size } must_==
        Map("Load" -> 8, "Unload" -> 8, "Fly" -> 4)
    }
    "keep the constant parameters of a schema" in {
      spareTire.groundActions.filter(_.name == "PutOn").map(_.toString).toSet must_==
        Set("PutOn(Flat, Axle)", "PutOn(Spare, Axle)")
    }
  }

  "the blocks world" should {
    "be solved by the plan of figure 10.3" in {
      val plan = List(
        ("MoveToTable", List("C", "A")),
        ("Move", List("B", "Table", "C")),
        ("Move", List("A", "Table", "B"))
      ).map { case (n, args) => blocksWorld.groundActions.find(a => a.name == n && a.args == args.map(Constant)).get }
      blocksWorld.isSolution(plan) must beTrue
    }
    "be solved by forward search with the plan of figure 10.3, the only one of three steps" in {
      names(ForwardPlanner(blocksWorld)) must_==
        Some(List("MoveToTable(C, A)", "Move(B, Table, C)", "Move(A, Table, B)"))
    }
    "be solved by SATPLAN with the same plan" in {
      names(SATPlan(blocksWorld, 5)) must_== Some(List("MoveToTable(C, A)", "Move(B, Table, C)", "Move(A, Table, B)"))
    }
  }

  "the spare tire problem" should {
    "be solved by forward search in three steps" in {
      val plan = ForwardPlanner(spareTire)
      (plan.map(spareTire.isSolution), plan.map(_.size), plan.map(_.last.toString)) must_==
        ((Some(true), Some(3), Some("PutOn(Spare, Axle)")))
    }
    "be solved by SATPLAN in three steps" in {
      val plan = SATPlan(spareTire, 5)
      (plan.map(spareTire.isSolution), plan.map(_.size), names(plan).map(_.toSet)) must_==
        ((Some(true), Some(3), Some(Set("Remove(Flat, Axle)", "Remove(Spare, Trunk)", "PutOn(Spare, Axle)"))))
    }
    "have no plan of two steps" in {
      SATPlan(spareTire, 2) must beNone
    }
    "have a plan of three steps and none of two with SATPlan on CDCL" in {
      val plan = SATPlan(spareTire, 5, SATPlan.cdcl)
      (plan.map(spareTire.isSolution), plan.map(_.size), SATPlan(spareTire, 2, SATPlan.cdcl)) must_==
        ((Some(true), Some(3), None))
    }
  }

  "the air cargo problem" should {
    "be solved by forward search in six steps" in {
      val plan = ForwardPlanner(airCargo)
      (plan.map(airCargo.isSolution), plan.map(_.size)) must_== ((Some(true), Some(6)))
    }
    "not be solved by an unapplicable plan" in {
      val fly = airCargo.groundActions.filter(_.name == "Fly")
      airCargo.isSolution(fly) must beFalse
    }
  }
}
