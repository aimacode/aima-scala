package aima.core.exercises

import aima.core.logic.fol.{Constant, Term}
import aima.core.planning.PlanningProblems.{atom, pos}
import aima.core.planning._
import org.specs2.mutable.Specification

/**
 * Tests of the exercises of chapter 10 (Classical Planning) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises10Spec extends Specification {

  // 10-Classical-Planning/ex_3
  "ch10_ex3: the applicable Fly actions are those of each plane from its airport to any airport" in {
    val (p1, p2, jfk, sfo) = (Constant("P1"), Constant("P2"), Constant("JFK"), Constant("SFO"))
    val state: State = Set(
      atom("At", p1, jfk),
      atom("At", p2, sfo),
      atom("Plane", p1),
      atom("Plane", p2),
      atom("Airport", jfk),
      atom("Airport", sfo)
    )
    val applicable = PlanningProblems.airCargo.groundActions
      .filter(a => a.name == "Fly" && a.isApplicable(state))
      .map(_.args)
      .toSet
    val enumerated: Set[List[Term]] = for {
      plane   <- state.filter(_.name == "Plane").map(_.args.head)
      at      <- state.filter(p => p.name == "At" && p.args.head == plane)
      airport <- state.filter(_.name == "Airport").map(_.args.head)
      if airport != at.args(1)
    } yield List(plane, at.args(1), airport)
    // the schemas are grounded with distinct objects, so that a plane never flies to the airport it is at
    applicable must beEqualTo(enumerated)
    applicable.size must beEqualTo(2)
  }

  // 10-Classical-Planning/ex_8
  "ch10_ex8: planners solve the Sussman anomaly, while solving its two subgoals one after the other does not" in {
    val problem = PlanningProblems.threeBlockTower
    ForwardPlanner(problem).exists(problem.isSolution) must beTrue
    GraphPlan(problem).map(_.flatten).exists(problem.isSolution) must beTrue
    PartialOrderPlanner(problem).exists(problem.isSolution) must beTrue
    val List(first, second) = problem.goal
    def inSequence(g1: Literal, g2: Literal): Option[State] =
      for {
        plan1 <- ForwardPlanner(problem.copy(goal = List(g1)))
        state <- problem.result(problem.initial, plan1)
        plan2 <- ForwardPlanner(problem.copy(initial = state, goal = List(g2)))
        last  <- problem.result(state, plan2)
      } yield last
    inSequence(first, second).map(problem.isGoal) must beSome(false)
    inSequence(second, first).map(problem.isGoal) must beSome(false)
  }

  // 10-Classical-Planning/ex_10
  "ch10_ex10: the planning graph of the air cargo problem grows monotonically, with symmetric mutexes" in {
    val problem = PlanningProblems.airCargo
    val graph   = Iterator.iterate(PlanningGraph(problem))(_.expand).drop(3).next()
    graph.literals.head must beEqualTo(problem.literals(problem.initial))
    graph.literals.zip(graph.literals.drop(1)).forall { case (s, next) => s.subsetOf(next) } must beTrue
    graph.literals.indices.forall { level =>
      val ls = graph.literals(level).toList
      ls.forall(l1 => ls.forall(l2 => graph.isMutex(level, l1, l2) == graph.isMutex(level, l2, l1)))
    } must beTrue
    graph.literals(3).contains(pos("At", Constant("C1"), Constant("JFK"))) must beTrue
  }
}
