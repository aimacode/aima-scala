package aima.core.planning

import aima.core.logic.fol.{Constant, Predicate, Subst, Substitution, Term, Variable}

import scala.annotation.tailrec

/**
  * A literal of a planning problem: an atom or its negation.
  *
  * @author Donato Meoli
  */
final case class Literal(atom: Predicate, positive: Boolean = true) {
  def unary_! : Literal = copy(positive = !positive)

  def holds(s: State): Boolean = s.contains(atom) == positive

  def subst(theta: Substitution): Literal = copy(atom = Subst.atom(theta, atom))

  override def toString: String = if (positive) atom.toString else s"~$atom"
}

object Literal {
  def holdAll(literals: List[Literal], s: State): Boolean = literals.forall(_.holds(s))
}

/**
  * A step of a plan: a primitive action or a high-level action (section 11.2).
  */
sealed trait PlanStep

/**
  * A ground action: its preconditions and effects are ground literals. Applying it removes the atoms of its
  * negative effects (the delete list) and adds those of its positive effects (the add list).
  */
final case class Action(name: String, args: List[Term], precond: List[Literal], effect: List[Literal])
    extends PlanStep {
  def isApplicable(s: State): Boolean = Literal.holdAll(precond, s)

  def result(s: State): State = s -- effect.filterNot(_.positive).map(_.atom) ++ effect.filter(_.positive).map(_.atom)

  override def toString: String = if (args.isEmpty) name else s"$name(${args.mkString(", ")})"
}

/**
  * A high-level action, refined into sequences of steps by a hierarchy.
  */
final case class HighLevelAction(name: String, args: List[Term] = Nil) extends PlanStep {
  override def toString: String = if (args.isEmpty) name else s"$name(${args.mkString(", ")})"
}

/**
  * An action schema in PDDL (section 10.1): a name with a list of parameters, the variables among which are bound
  * to objects of the problem, and preconditions and effects that may mention them.
  */
final case class ActionSchema(name: String, parameters: List[Term], precond: List[Literal], effect: List[Literal]) {
  def variables: List[Variable] = parameters.collect { case v: Variable => v }

  def ground(objects: List[Constant]): Action = {
    val theta: Substitution = variables.zip(objects).toMap
    Action(name, parameters.map(Subst.term(theta, _)), precond.map(_.subst(theta)), effect.map(_.subst(theta)))
  }
}

/**
  * A planning problem in PDDL (section 10.1): an initial state, a goal (a conjunction of literals) and the action
  * schemas.
  *
  * The ground actions bind the variables of each schema to distinct objects, as the inequality constraints of the
  * blocks world (figure 10.3) ask, and only those whose static preconditions (on the predicates that no action
  * changes, such as Cargo or Plane in the air cargo problem) hold in the initial state are kept.
  *
  * @author Donato Meoli
  */
final case class PlanningProblem(initial: State, goal: List[Literal], actions: List[ActionSchema]) {

  def isGoal(s: State): Boolean = Literal.holdAll(goal, s)

  /** The predicate symbols that some action changes. */
  lazy val fluentNames: Set[String] = actions.flatMap(_.effect.map(_.atom.name)).toSet

  def isFluent(p: Predicate): Boolean = fluentNames.contains(p.name)

  /** The objects of the problem: the constants of the initial state, of the goal and of the action schemas. */
  lazy val objects: List[Constant] = {
    val atoms = initial.toList ++ goal.map(_.atom) ++ actions.flatMap(a => (a.precond ++ a.effect).map(_.atom))
    val terms = atoms.flatMap(_.args) ++ actions.flatMap(_.parameters)
    terms.collect { case c: Constant => c }.distinct.sortBy(_.name)
  }

  lazy val groundActions: List[Action] = for {
    schema  <- actions
    binding <- objects.combinations(schema.variables.size).flatMap(_.permutations).toList
    action = schema.ground(binding)
    if Literal.holdAll(action.precond.filterNot(l => isFluent(l.atom)), initial)
  } yield action

  /** The ground fluents: the atoms of fluent predicates in the initial state, the ground actions and the goal. */
  lazy val fluents: List[Predicate] = {
    val atoms = initial.toList ++ groundActions.flatMap(a => (a.precond ++ a.effect).map(_.atom)) ++ goal.map(_.atom)
    atoms.filter(isFluent).distinct
  }

  /** The literals of the goal on fluents. */
  lazy val fluentGoal: List[Literal] = goal.filter(l => isFluent(l.atom))

  /** Whether the literals of the goal on static predicates hold: they hold in every state, or in none. */
  lazy val staticGoalHolds: Boolean = Literal.holdAll(goal.filterNot(l => isFluent(l.atom)), initial)

  /** The preconditions of a ground action on fluents (the static ones hold by construction of the action). */
  def fluentPrecond(a: Action): List[Literal] = a.precond.filter(l => isFluent(l.atom)).distinct

  /** The effects of a ground action as RESULT applies them: an atom both deleted and added is added. */
  def fluentEffect(a: Action): List[Literal] = {
    val adds = a.effect.filter(_.positive).map(_.atom).toSet
    a.effect.filter(l => l.positive || !adds.contains(l.atom)).distinct
  }

  /** The state as a set of literals on the fluents, a negative literal for each fluent that does not hold. */
  def literals(s: State): Set[Literal] = fluents.map(f => Literal(f, s.contains(f))).toSet

  def result(s: State, plan: List[Action]): Option[State] = PlanningProblem.result(s, plan)

  def isSolution(plan: List[Action]): Boolean = result(initial, plan).exists(isGoal)
}

object PlanningProblem {

  /** RESULT(s, plan): the state after executing the plan, if each of its actions is applicable in turn. */
  @tailrec def result(s: State, plan: List[Action]): Option[State] = plan match {
    case Nil => Some(s)
    case a :: rest =>
      if (a.isApplicable(s)) result(a.result(s), rest)
      else None
  }
}
