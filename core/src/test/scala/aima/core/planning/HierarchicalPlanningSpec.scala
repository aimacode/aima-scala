package aima.core.planning

import aima.core.logic.fol.{Constant, Term}
import org.specs2.mutable.Specification

/**
  * The refinements of figure 11.4 for going to San Francisco airport (and then to Honolulu) and for navigating in
  * a grid, searched by HIERARCHICAL-SEARCH and ANGELIC-SEARCH.
  */
object GoToSFO {
  import PlanningProblems.{atom, pos, neg}

  val Home: Constant    = Constant("Home")
  val SFO: Constant     = Constant("SFO")
  val SFOLTP: Constant  = Constant("SFOLongTermParking")
  val HNL: Constant     = Constant("HNL")

  def at(place: Term): Literal = pos("At", place)

  val haveCar: Literal = pos("Have", Constant("Car"))

  def primitive(name: String, from: Constant, to: Constant, precond: List[Literal]): Action =
    Action(name, List(from, to), precond, List(neg("At", from), at(to)))

  val drive: Action   = primitive("Drive", Home, SFOLTP, List(at(Home), haveCar))
  val shuttle: Action = primitive("Shuttle", SFOLTP, SFO, List(at(SFOLTP)))
  val taxi: Action    = primitive("Taxi", Home, SFO, List(at(Home)))
  val fly: Action     = primitive("Fly", SFO, HNL, List(at(SFO)))

  val go: HighLevelAction  = HighLevelAction("Go", List(Home, SFO))
  val act: HighLevelAction = HierarchicalSearch.Act

  val library: List[Refinement] = List(
    Refinement(go, Nil, List(drive, shuttle)),
    Refinement(go, Nil, List(taxi)),
    Refinement(act, Nil, List(go, fly))
  )

  /** Both refinements of Go(Home, SFO) take the agent from home to SFO, and Act then takes it to Honolulu. */
  val exact: Map[HighLevelAction, AngelicDescription] = Map(
    go  -> AngelicDescription(List(at(Home)), add = Set(atom("At", SFO)), delete = Set(atom("At", Home))),
    act -> AngelicDescription(List(at(Home)), add = Set(atom("At", HNL)), delete = Set(atom("At", Home)))
  )

  val hierarchy: AngelicHierarchy = AngelicHierarchy(library, exact, exact)

  def problem(initial: State, goal: Literal): PlanningProblem = PlanningProblem(initial, List(goal), Nil)

  val withCar: State    = Set(atom("At", Home), atom("Have", Constant("Car")))
  val withoutCar: State = Set(atom("At", Home))
}

/**
  * Navigate([a, b], [x, y]) in a 3 &times; 3 grid, with the recursive refinements of figure 11.4.
  */
object Navigate {
  import PlanningProblems.{atom, pos, neg}

  val size = 3

  def c(i: Int): Constant                 = Constant(i.toString)
  def at(a: Int, b: Int): Literal         = pos("At", c(a), c(b))
  def navigate(a: Int, b: Int, x: Int, y: Int): HighLevelAction = HighLevelAction("Navigate", List(c(a), c(b), c(x), c(y)))

  def move(name: String, a: Int, b: Int, a2: Int, b2: Int): Action =
    Action(name, List(c(a), c(b)), List(at(a, b)), List(neg("At", c(a), c(b)), at(a2, b2)))

  val hierarchy: Hierarchy = new Hierarchy {
    def refinements(hla: HighLevelAction, state: State): List[List[PlanStep]] = hla.args.map(_.toString.toInt) match {
      case List(a, b, x, y) if hla.name == "Navigate" && state.contains(atom("At", c(a), c(b))) =>
        if (a == x && b == y) List(Nil)
        else
          List(("Left", a - 1, b), ("Right", a + 1, b), ("Down", a, b - 1), ("Up", a, b + 1)).collect {
            case (name, a2, b2) if a2 >= 1 && a2 <= size && b2 >= 1 && b2 <= size =>
              List(move(name, a, b, a2, b2), navigate(a2, b2, x, y))
          }
      case _ => Nil
    }
  }
}

/**
  * @author Donato Meoli
  */
class HierarchicalPlanningSpec extends Specification {
  import GoToSFO._

  "HIERARCHICAL-SEARCH" should {
    "drive and take the shuttle to SFO, the first refinement, when there is a car" in {
      HierarchicalSearch(problem(withCar, at(SFO)), hierarchy, List(go)) must_== Some(List(drive, shuttle))
    }
    "take a taxi to SFO when there is no car" in {
      HierarchicalSearch(problem(withoutCar, at(SFO)), hierarchy, List(go)) must_== Some(List(taxi))
    }
    "refine Act into a plan to Honolulu" in {
      HierarchicalSearch(problem(withoutCar, at(HNL)), hierarchy) must_== Some(List(taxi, fly))
    }
    "fail when no refinement reaches the goal" in {
      HierarchicalSearch(problem(withoutCar, at(SFOLTP)), hierarchy) must beNone
    }
    "navigate with the recursive refinements of figure 11.4 along a shortest path" in {
      val plan = HierarchicalSearch(
        PlanningProblem(Set(Navigate.at(1, 1).atom), List(Navigate.at(3, 2)), Nil),
        Navigate.hierarchy,
        List(Navigate.navigate(1, 1, 3, 2))
      )
      plan.map(_.map(_.name)) must_== Some(List("Right", "Right", "Up"))
    }
  }

  "ANGELIC-SEARCH" should {
    "commit to Go(Home, SFO) and Fly(SFO, HNL) and decompose them, with a car" in {
      AngelicSearch(problem(withCar, at(HNL)), hierarchy, List(act)) must_== Some(List(drive, shuttle, fly))
    }
    "decompose Go(Home, SFO) into a taxi ride, without a car" in {
      AngelicSearch(problem(withoutCar, at(HNL)), hierarchy, List(act)) must_== Some(List(taxi, fly))
    }
    "return a primitive plan that reaches the goal" in {
      AngelicSearch(problem(withoutCar, at(SFO)), hierarchy, List(go)) must_== Some(List(taxi))
    }
    "fail when the optimistic descriptions cannot reach the goal" in {
      AngelicSearch(problem(withoutCar, at(SFOLTP)), hierarchy, List(act)) must beNone
    }
    "compute the reachable sets of an angelic description" in {
      val description = AngelicDescription(
        List(at(Home)),
        delete = Set(PlanningProblems.atom("At", Home)),
        possiblyAdd = Set(PlanningProblems.atom("At", SFO), PlanningProblems.atom("At", HNL))
      )
      description.reach(withoutCar).size must_== 4
    }
  }
}
