package aima.core.planning

import aima.core.logic.fol.{Constant, Variable}
import aima.core.planning.PlanningProblems.{atom, neg, pos}

/**
  * <pre>
  * Actors(A, B)
  * Init(At(A, LeftBaseline) &and; At(B, RightNet) &and;
  *      Approaching(Ball, RightBaseline) &and; Partner(A, B) &and; Partner(B, A)
  * Goal(Returned(Ball) &and; (At(x, RightNet) &or; At(x, LeftNet))
  * Action(Hit(actor, Ball),
  *      PRECOND: Approaching(Ball, loc) &and; At(actor, loc)
  *      EFFECT: Returned(Ball))
  * Action(Go(actor, to),
  *      PRECOND: At(actor, loc) &and; to &ne; loc,
  *      EFFECT: At(actor, to) &and; &not; At(actor, loc))
  * </pre>
  *
  * Figure 11.10 (3rd edition; 18.1 in the 4th edition): the doubles tennis problem.
  *
  * The schemas are those of [[PlanningProblem]], whose grounding binds only the parameters, so loc is a parameter
  * too, Hit(actor, Ball, loc) and Go(actor, to, loc), and to &ne; loc holds because the variables are bound to
  * distinct objects. The declaration Actors(A, B) becomes the static atoms Actor(A) and Actor(B), and Location(l)
  * types the four locations, so that the variables range over actors and locations only. NoOp(actor) is the dummy
  * action with no effect of the 4th edition. The goal, a disjunction with the variable x, is not a conjunction of
  * literals: it is split into one problem for each actor x and net, and a state is a goal if it is a goal of one of
  * them.
  *
  * The multiagent part is kept minimal: a joint action gives one ground action to each actor, it is applicable
  * when all its actions are, and its result applies all their effects, the deletions before the additions; a
  * joint plan is a sequence of joint actions. Each problem is also a single-agent planning problem over all the
  * actions, which [[ForwardPlanner]] solves.
  *
  * @author Donato Meoli
  */
object DoublesTennis {

  val actors: List[Constant]    = List(Constant("A"), Constant("B"))
  val locations: List[Constant] = List("LeftBaseline", "RightBaseline", "LeftNet", "RightNet").map(Constant)
  val ball: Constant            = Constant("Ball")

  val initial: State = Set(
    atom("At", Constant("A"), Constant("LeftBaseline")),
    atom("At", Constant("B"), Constant("RightNet")),
    atom("Approaching", ball, Constant("RightBaseline")),
    atom("Partner", Constant("A"), Constant("B")),
    atom("Partner", Constant("B"), Constant("A"))
  ) ++ actors.map(a => atom("Actor", a)) ++ locations.map(l => atom("Location", l))

  val actions: List[ActionSchema] = {
    val (actor, to, loc) = (Variable("actor"), Variable("to"), Variable("loc"))
    List(
      ActionSchema(
        "Hit",
        List(actor, ball, loc),
        List(pos("Actor", actor), pos("Location", loc), pos("Approaching", ball, loc), pos("At", actor, loc)),
        List(pos("Returned", ball))
      ),
      ActionSchema(
        "Go",
        List(actor, to, loc),
        List(pos("Actor", actor), pos("Location", to), pos("Location", loc), pos("At", actor, loc)),
        List(pos("At", actor, to), neg("At", actor, loc))
      ),
      ActionSchema("NoOp", List(actor), List(pos("Actor", actor)), Nil)
    )
  }

  /** The problems of the disjuncts of the goal: Returned(Ball) and At(x, net), for each actor x and net. */
  val problems: List[PlanningProblem] = for {
    x   <- actors
    net <- List(Constant("RightNet"), Constant("LeftNet"))
  } yield PlanningProblem(initial, List(pos("Returned", ball), pos("At", x, net)), actions)

  /** The ground actions, the same in every problem. */
  def groundActions: List[Action] = problems.head.groundActions

  /** The ground action with the given name and arguments, if there is one. */
  def action(name: String, args: String*): Option[Action] =
    groundActions.find(a => a.name == name && a.args == args.toList.map(Constant))

  def isGoal(s: State): Boolean = problems.exists(_.isGoal(s))

  def isSolution(plan: List[Action]): Boolean = problems.exists(_.isSolution(plan))

  /** A shortest plan, the shortest of those that [[ForwardPlanner]] finds for the disjuncts of the goal. */
  def shortestPlan: Option[List[Action]] = problems.flatMap(ForwardPlanner(_)).sortBy(_.size).headOption

  /** The result of a joint action, or None if one of its actions is not applicable. */
  def jointResult(s: State, joint: List[Action]): Option[State] =
    if (joint.forall(_.isApplicable(s)))
      Some(s -- joint.flatMap(_.effect.filterNot(_.positive).map(_.atom)) ++ joint.flatMap(_.effect.filter(_.positive).map(_.atom)))
    else None

  /** Whether the joint plan leads from the initial state to a goal. */
  def isJointSolution(plan: List[List[Action]]): Boolean =
    plan.foldLeft(Option(initial))((s, joint) => s.flatMap(jointResult(_, joint))).exists(isGoal)

  /** The joint plan of section 18.1 (11.4 in the 3rd edition), A: [Go(A, RightBaseline), Hit(A, Ball)] and B:
    * [NoOp(B), NoOp(B)], or None if its actions were not grounded.
    */
  val plan1: Option[List[List[Action]]] = for {
    go    <- action("Go", "A", "RightBaseline", "LeftBaseline")
    hit   <- action("Hit", "A", "Ball", "RightBaseline")
    noOpB <- action("NoOp", "B")
  } yield List(List(go, noOpB), List(hit, noOpB))
}
