package aima.core.exercises

import aima.core.planning.GoToSFO._
import aima.core.planning.PlanningProblems.atom
import aima.core.planning.{AngelicDescription, AngelicHierarchy, AngelicSearch, PlanStep}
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
}
