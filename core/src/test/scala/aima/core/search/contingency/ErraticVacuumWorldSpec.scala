package aima.core.search.contingency

import aima.core.search.contingency.{ErraticVacuumWorld => W, Step => PlanStep}
import org.specs2.mutable.Specification

import scala.reflect.{ClassTag, classTag}

/**
 * @author Donato Meoli
 */
class ErraticVacuumWorldSpec extends Specification {

  // outside the search object, so that classTag does not find the implicit tags being defined
  val actionTag: ClassTag[W.VacuumAction] = classTag[W.VacuumAction]
  val stateTag: ClassTag[W.VacuumState]   = classTag[W.VacuumState]

  object andOr extends AndOrGraphSearch[W.VacuumAction, W.VacuumState] {
    override implicit val aCT: ClassTag[W.VacuumAction] = actionTag
    override implicit val sCT: ClassTag[W.VacuumState]  = stateTag
  }

  "Suck must be erratic, as in the vacuum_world of aima-python" in {
    (W.results(W.states(1), W.Suck) must_== List(W.states(5), W.states(7))) and
      (W.results(W.states(2), W.Suck) must_== List(W.states(4), W.states(8))) and
      (W.results(W.states(3), W.Suck) must_== List(W.states(7))) and
      (W.results(W.states(7), W.Suck) must_== List(W.states(7), W.states(3))) and
      (W.results(W.states(1), W.MoveRight) must_== List(W.states(2)))
  }

  "AND-OR search must find the plan of the book from state 1: [Suck, if State = 5 then [Right, Suck] else []]" in {
    andOr.andOrGraphSearch(new W.ErraticVacuumProblem(W.states(1))) must_== ConditionalPlan(
      List(
        ActionStep(W.Suck),
        ConditionedSubPlan(W.states(5), ConditionalPlan(List(ActionStep(W.MoveRight), ActionStep(W.Suck)))),
        ConditionedSubPlan(W.states(7), ConditionalPlan.emptyPlan)
      )
    )
  }

  def reaches(state: W.VacuumState, steps: List[PlanStep]): Boolean = steps match {
    case Nil => state.a == W.Clean && state.b == W.Clean
    case ActionStep(a: W.VacuumAction) :: rest =>
      W.results(state, a).forall(s => reaches(s, rest))
    case conditions =>
      conditions.collectFirst { case ConditionedSubPlan(`state`, plan) => plan.steps } match {
        case Some(subPlan) => reaches(state, subPlan)
        case None          => false
      }
  }

  "the plan from every state must reach the goal whatever the outcomes" in {
    W.states.values.toList.map { s =>
      andOr.andOrGraphSearch(new W.ErraticVacuumProblem(s)) match {
        case plan: ConditionalPlan      => reaches(s, plan.steps)
        case ConditionalPlanningFailure => false
      }
    } must_== List.fill(8)(true)
  }
}
