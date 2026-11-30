package aima.core.planning

import aima.core.logic.fol.Predicate
import aima.core.logic.propositional.{CDCLSatisfiable, Clause, DPLLSatisfiable, Model, Symbol, Literal => PropLiteral}

import scala.annotation.tailrec

/**
  * <pre>
  * function SATPLAN(init, transition, goal, T<sub>max</sub>) returns solution or failure
  *   inputs: init, transition, goal, constitute a description of the problem
  *           T<sub>max</sub>, an upper limit for plan length
  *
  *   for t = 0 to T<sub>max</sub> do
  *     cnf &larr; TRANSLATE-TO-SAT(init, transition, goal, t)
  *     model &larr; SAT-SOLVER(cnf)
  *     if model is not null then
  *       return EXTRACT-SOLUTION(model)
  *   return failure
  * </pre>
  *
  * Figure 7.22 (3rd and 4th edition): the SATPLAN algorithm, here for the PDDL problems of section 10.1 (as in
  * section 10.4.1). TRANSLATE-TO-SAT asserts the initial state at time 0 (every fluent not in it is false) and the
  * goal at time t; for each step i &lt; t it adds the precondition axioms (an action at i implies its preconditions
  * at i), the effect axioms (an action at i implies its effects at i + 1), the frame axioms (a fluent keeps its
  * value from i to i + 1 unless an action at i changes it; together with the effect axioms, they are the
  * successor-state axioms of section 7.7.1) and the action exclusion axioms, which allow exactly one action per
  * step. SAT-SOLVER is DPLL by default, given the symbols in order of time (the actions of step i before the
  * fluents of time i + 1), so that it branches on actions and the fluents follow by unit propagation.
  * EXTRACT-SOLUTION reads the actions true in the model. The SAT solver is a parameter, as in aima-python's
  * planning.py: DPLL or the CDCL solver of CDCLSatisfiable.
  *
  * @author Donato Meoli
  */
object SATPlan {

  /** A SAT solver: a model of the clauses, if any, given their symbols in the order to branch on. */
  type SATSolver = (Set[Clause], List[Symbol]) => Option[Model]

  val dpll: SATSolver = DPLLSatisfiable.dpll(_, _, Map.empty)

  val cdcl: SATSolver = CDCLSatisfiable.satSolver

  def apply(problem: PlanningProblem, tMax: Int, satSolver: SATSolver = dpll): Option[List[Action]] = {
    @tailrec def plan(t: Int): Option[List[Action]] =
      if (t > tMax) None
      else
        satSolver(translateToSAT(problem, t), symbols(problem, t)) match {
          case Some(model) => Some(extractSolution(problem, model, t))
          case None        => plan(t + 1)
        }
    plan(0)
  }

  def fluentSymbol(f: Predicate, t: Int): Symbol = Symbol(s"$f^$t")

  def actionSymbol(a: Action, t: Int): Symbol = Symbol(s"$a^$t")

  /** The symbols of TRANSLATE-TO-SAT(problem, t) in order of time. */
  def symbols(problem: PlanningProblem, t: Int): List[Symbol] =
    problem.fluents.map(fluentSymbol(_, 0)) ++ (0 until t).toList.flatMap { i =>
      problem.groundActions.map(actionSymbol(_, i)) ++ problem.fluents.map(fluentSymbol(_, i + 1))
    }

  def translateToSAT(problem: PlanningProblem, t: Int): Set[Clause] = {
    val fluents = problem.fluents
    val actions = problem.groundActions

    def lit(s: Symbol, positive: Boolean): PropLiteral = PropLiteral(s, positive)
    def adds(a: Action): Set[Predicate]                = a.effect.filter(_.positive).map(_.atom).toSet
    def deletes(a: Action): Set[Predicate]             = a.effect.filterNot(_.positive).map(_.atom).toSet -- adds(a)

    val init: List[Clause] = fluents.map(f => Set(lit(fluentSymbol(f, 0), problem.initial.contains(f))))

    // a static goal atom holds or fails at every time: then it needs no clause, or the empty clause
    val goal: List[Clause] = problem.goal.flatMap { l =>
      if (problem.isFluent(l.atom)) List(Set(lit(fluentSymbol(l.atom, t), l.positive)))
      else if (l.holds(problem.initial)) Nil
      else List(Set.empty[PropLiteral])
    }

    val transition: List[Clause] = (0 until t).toList.flatMap { i =>
      val stepActions = actions.map(a => (a, actionSymbol(a, i)))
      val precond = for {
        (a, s) <- stepActions
        l      <- a.precond if problem.isFluent(l.atom)
      } yield Set(lit(s, positive = false), lit(fluentSymbol(l.atom, i), l.positive))
      val effects = for {
        (a, s) <- stepActions
        (f, positive) <- adds(a).toList.map(_ -> true) ++ deletes(a).toList.map(_ -> false)
      } yield Set(lit(s, positive = false), lit(fluentSymbol(f, i + 1), positive))
      val frame = fluents.flatMap { f =>
        val adders   = stepActions.collect { case (a, s) if adds(a).contains(f) => lit(s, positive = true) }
        val deleters = stepActions.collect { case (a, s) if deletes(a).contains(f) => lit(s, positive = true) }
        List(
          deleters.toSet + lit(fluentSymbol(f, i), positive = false) + lit(fluentSymbol(f, i + 1), positive = true),
          adders.toSet + lit(fluentSymbol(f, i), positive = true) + lit(fluentSymbol(f, i + 1), positive = false)
        )
      }
      val symbols    = stepActions.map(_._2)
      val atLeastOne = symbols.map(lit(_, positive = true)).toSet
      val atMostOne = for {
        (s1, j) <- symbols.zipWithIndex
        s2      <- symbols.drop(j + 1)
      } yield Set(lit(s1, positive = false), lit(s2, positive = false))
      precond ++ effects ++ frame ++ (atLeastOne :: atMostOne)
    }

    (init ++ goal ++ transition).toSet
  }

  def extractSolution(problem: PlanningProblem, model: Model, t: Int): List[Action] =
    (0 until t).toList.flatMap(i => problem.groundActions.find(a => model.get(actionSymbol(a, i)).contains(true)))
}
