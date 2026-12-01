package aima.core.exercises

import aima.core.planning.GoToSFO._
import aima.core.logic.fol.{Constant, Variable}
import aima.core.planning.PlanningProblems.{atom, neg, pos}
import aima.core.planning.{ActionSchema, AngelicDescription, AngelicHierarchy, AngelicSearch, ForwardPlanner, PlanStep, PlanningProblem}
import org.specs2.mutable.Specification

/**
 * Tests of the exercises of chapter 11 (Planning and Acting in the Real World) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises11Spec extends Specification {

  // 11-Planning-And-Acting-In-The-Real-World/ex_5
  "ch11_ex5: the pessimistic reachable set of every HLA sequence is a subset of the optimistic one" in {
    // Go may end at SFO or at its long-term parking, and surely ends at SFO only by taxi, which needs no car
    val optimistic = Map(
      go  -> AngelicDescription(List(at(Home)), delete = Set(atom("At", Home)), possiblyAdd = Set(atom("At", SFO), atom("At", SFOLTP))),
      act -> AngelicDescription(List(at(Home)), delete = Set(atom("At", Home)), possiblyAdd = Set(atom("At", HNL), atom("At", SFO)))
    )
    val pessimistic = Map(
      go  -> AngelicDescription(List(at(Home)), add = Set(atom("At", SFO)), delete = Set(atom("At", Home))),
      act -> AngelicDescription(List(at(Home)), add = Set(atom("At", HNL)), delete = Set(atom("At", Home)))
    )
    val angelic = AngelicHierarchy(library, optimistic, pessimistic)
    val sequences: List[List[PlanStep]] =
      List(List(go), List(act), List(go, fly), List(drive, shuttle), List(taxi, fly), List(go, go), List(act, act))
    (for {
      initial  <- List(withCar, withoutCar)
      sequence <- sequences
    } yield {
      val minus = AngelicSearch.reachMinus(angelic, initial, sequence)
      val plus  = AngelicSearch.reachPlus(angelic, initial, sequence)
      minus.subsetOf(plus)
    }).forall(identity) must beTrue
    AngelicSearch.reachMinus(angelic, withoutCar, List(go, fly)) must beEqualTo(Set(Set(atom("At", HNL))))
    AngelicSearch.reachPlus(angelic, withoutCar, List(go)).size must beEqualTo(4)
  }

  // 11-Planning-And-Acting-In-The-Real-World/ex_7
  "ch11_ex7: swapping two registers takes three assignments through a temporary one" in {
    val List(r1, r2, t, va, vb, vz) = List("R1", "R2", "T", "Va", "Vb", "Vz").map(Constant(_))
    val List(x, y, v, w)            = List("x", "y", "v", "w").map(Variable(_))
    val problem = PlanningProblem(
      Set(atom("Value", r1, va), atom("Value", r2, vb), atom("Value", t, vz)) ++
        List(r1, r2, t).map(atom("Register", _)) ++ List(va, vb, vz).map(atom("Val", _)),
      List(pos("Value", r1, vb), pos("Value", r2, va)),
      List(
        ActionSchema("Assign", List(x, y, v, w),
          List(pos("Value", y, v), pos("Value", x, w), pos("Register", x), pos("Register", y), pos("Val", v), pos("Val", w)),
          List(pos("Value", x, v), neg("Value", x, w)))
      )
    )
    val plan = ForwardPlanner(problem)
    plan.map(_.size) must beSome(3)
    plan.exists(problem.isSolution) must beTrue
    plan.exists(_.exists(_.args.headOption.contains(t))) must beTrue
  }
}
