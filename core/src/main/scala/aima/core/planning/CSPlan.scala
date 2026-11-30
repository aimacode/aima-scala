package aima.core.planning

import aima.core.logic.fol.Predicate
import aima.core.search.csp.{ACSearchSolver, ACSolver, Constraint, NaryCSP}

import scala.annotation.tailrec

/** A variable of the CSP of a plan: the action of a step, or the value of a fluent at a time. */
sealed trait CSPlanVariable

final case class ActionAt(step: Int) extends CSPlanVariable {
  override def toString: String = s"action_$step"
}

final case class FluentAt(fluent: Predicate, time: Int) extends CSPlanVariable {
  override def toString: String = s"${fluent}_$time"
}

/** A value of the CSP of a plan: a ground action, or a truth value. */
sealed trait CSPlanValue

final case class ActionValue(action: Action) extends CSPlanValue {
  override def toString: String = action.toString
}

final case class TruthValue(value: Boolean) extends CSPlanValue {
  override def toString: String = value.toString
}

/**
  * Planning as constraint satisfaction (section 10.4.3 of the 3rd edition; 11.2.4 in the 4th edition): for each
  * length T = 1, 2, ... up to a maximum, a CSP with a variable action_i for each step i &lt; T, whose domain is the
  * ground actions, and a boolean variable f_t for each fluent f and time t &le; T, with the constraints
  *   - of the initial state, f_0 = true for the fluents in it and false for the others;
  *   - of the goal, f_T equal to the sign of each goal literal on f;
  *   - of the preconditions, f_i equal to the sign of each precondition literal on f of the action of step i;
  *   - of the effects, f_(i+1) equal to the sign of each effect literal on f of the action of step i;
  *   - of the frame, f_(i+1) = f_i unless the action of step i has an effect on f.
  * The plan is the sequence of the values of action_0, ..., action_(T-1) in the first solution found; the CSP
  * solver, arc consistency with domain splitting by default (aima-python's CSPlan with ac_search_solver), is a
  * parameter.
  *
  * @author Donato Meoli
  */
object CSPlan {

  type CSPSolver = NaryCSP[CSPlanVariable, CSPlanValue] => Option[Map[CSPlanVariable, CSPlanValue]]

  val acSearch: CSPSolver = csp => ACSearchSolver[CSPlanVariable, CSPlanValue](csp, ACSolver.satUp[CSPlanVariable, CSPlanValue])

  def apply(problem: PlanningProblem, maxLength: Int, solver: CSPSolver = acSearch): Option[List[Action]] = {
    @tailrec def plan(length: Int): Option[List[Action]] =
      if (length > maxLength) None
      else
        solver(translateToCSP(problem, length)) match {
          case Some(solution) =>
            Some((0 until length).toList.map(i => solution(ActionAt(i))).collect { case ActionValue(a) => a })
          case None => plan(length + 1)
        }

    if (!problem.staticGoalHolds) None
    else if (problem.isGoal(problem.initial)) Some(Nil)
    else plan(1)
  }

  /** The constraint that x has the value v if the action of its step is a. */
  private def ifAction(
      x: CSPlanVariable,
      v: CSPlanValue,
      step: ActionAt,
      a: ActionValue
  ): Constraint[CSPlanVariable, CSPlanValue] =
    Constraint[CSPlanVariable, CSPlanValue](
      List(x, step),
      {
        case List(xValue, stepValue) => stepValue != a || xValue == v
        case _                       => true
      },
      s"if $step = $a then $x = $v"
    )

  /** The CSP of the plans of the given length. */
  def translateToCSP(problem: PlanningProblem, length: Int): NaryCSP[CSPlanVariable, CSPlanValue] = {
    val actions  = problem.groundActions
    val fluents  = problem.fluents
    val booleans = List[CSPlanValue](TruthValue(true), TruthValue(false))
    val steps    = (0 until length).toList

    val actionVariables: List[CSPlanVariable] = steps.map(ActionAt)
    val fluentVariables: List[CSPlanVariable] = (0 to length).toList.flatMap(t => fluents.map(FluentAt(_, t)))
    val domains: Map[CSPlanVariable, List[CSPlanValue]] =
      actionVariables.map(_ -> actions.map(a => ActionValue(a): CSPlanValue)).toMap ++
        fluentVariables.map(_ -> booleans).toMap

    val init = fluents.map { f =>
      Constraint.isValue[CSPlanVariable, CSPlanValue](FluentAt(f, 0), TruthValue(problem.initial.contains(f)))
    }
    val goal = problem.fluentGoal.map { l =>
      Constraint.isValue[CSPlanVariable, CSPlanValue](FluentAt(l.atom, length), TruthValue(l.positive))
    }
    val precond = for {
      i <- steps
      a <- actions
      l <- problem.fluentPrecond(a)
    } yield ifAction(FluentAt(l.atom, i), TruthValue(l.positive), ActionAt(i), ActionValue(a))
    val effect = for {
      i <- steps
      a <- actions
      l <- problem.fluentEffect(a)
    } yield ifAction(FluentAt(l.atom, i + 1), TruthValue(l.positive), ActionAt(i), ActionValue(a))
    val frame = for {
      f <- fluents
      changers = actions.filter(a => problem.fluentEffect(a).exists(_.atom == f)).map(a => ActionValue(a): CSPlanValue)
      i <- steps
    } yield Constraint[CSPlanVariable, CSPlanValue](
      List(FluentAt(f, i), ActionAt(i), FluentAt(f, i + 1)),
      {
        case List(before, a, after) => changers.contains(a) || before == after
        case _                      => true
      },
      s"frame($f, $i)"
    )

    NaryCSP(actionVariables ++ fluentVariables, domains, init ++ goal ++ precond ++ effect ++ frame)
  }
}
