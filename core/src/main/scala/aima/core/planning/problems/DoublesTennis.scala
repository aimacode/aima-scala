package aima.core.planning.problems

import scala.annotation.tailrec

/** A ground atom, such as At(A, LeftBaseline). */
final case class Atom(predicate: String, args: List[String]) {
  override def toString: String = args.mkString(s"$predicate(", ", ", ")")
}

/** A ground action: applicable when its preconditions hold, its result deletes and then adds atoms. */
final case class GroundAction(name: String, args: List[String], precondition: Set[Atom], add: Set[Atom], delete: Set[Atom]) {
  def isApplicable(state: Set[Atom]): Boolean = precondition.subsetOf(state)

  override def toString: String = args.mkString(s"$name(", ", ", ")")
}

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
  * Figure 11.10 (3rd edition; 18.1 in the 4th edition).
  *
  * A self-contained description of the problem, with its own minimal types for ground atoms and actions (a
  * general planning module would supply the schemas and their grounding). The action schemas are grounded for
  * each actor and location, the free variable loc being the location of the actor; NoOp(actor) is the dummy action
  * with no effect. A joint action gives one action to each actor, in the order of the actors; it is applicable
  * when all its actions are, and its result applies all their effects, the deletions before the additions.
  */
object DoublesTennis {

  val actors: List[String]    = List("A", "B")
  val locations: List[String] = List("LeftBaseline", "RightBaseline", "LeftNet", "RightNet")

  def at(actor: String, location: String): Atom = Atom("At", List(actor, location))
  def approaching(location: String): Atom       = Atom("Approaching", List("Ball", location))
  val returned: Atom                            = Atom("Returned", List("Ball"))

  val initialState: Set[Atom] = Set(
    at("A", "LeftBaseline"),
    at("B", "RightNet"),
    approaching("RightBaseline"),
    Atom("Partner", List("A", "B")),
    Atom("Partner", List("B", "A"))
  )

  /** Returned(Ball) and some actor x at the net, the goal of the problem. */
  def isGoal(state: Set[Atom]): Boolean =
    state.contains(returned) && actors.exists(x => state.contains(at(x, "RightNet")) || state.contains(at(x, "LeftNet")))

  def hit(actor: String, location: String): GroundAction =
    GroundAction("Hit", List(actor, "Ball"), Set(approaching(location), at(actor, location)), Set(returned), Set.empty)

  def go(actor: String, to: String, location: String): GroundAction =
    GroundAction("Go", List(actor, to), Set(at(actor, location)), Set(at(actor, to)), Set(at(actor, location)))

  def noOp(actor: String): GroundAction = GroundAction("NoOp", List(actor), Set.empty, Set.empty, Set.empty)

  /** The ground actions of the actor that are applicable in the state, NoOp first. */
  def actions(state: Set[Atom], actor: String): List[GroundAction] = {
    val grounded = noOp(actor) :: locations.flatMap { location =>
      hit(actor, location) :: locations.filter(_ != location).map(to => go(actor, to, location))
    }
    grounded.filter(_.isApplicable(state))
  }

  /** The joint actions applicable in the state: every combination of the applicable actions of the actors. */
  def jointActions(state: Set[Atom]): List[List[GroundAction]] =
    actors.foldRight(List(List.empty[GroundAction])) { (actor, rest) =>
      for {
        action <- actions(state, actor)
        others <- rest
      } yield action :: others
    }

  /** The result of the joint action, or None if one of its actions is not applicable. */
  def result(state: Set[Atom], joint: List[GroundAction]): Option[Set[Atom]] =
    if (joint.forall(_.isApplicable(state))) Some(state -- joint.flatMap(_.delete) ++ joint.flatMap(_.add))
    else None

  /** Whether the joint plan, a sequence of joint actions, leads from the initial state to a goal. */
  def isSolution(plan: List[List[GroundAction]]): Boolean =
    plan.foldLeft(Option(initialState))((state, joint) => state.flatMap(result(_, joint))).exists(isGoal)

  /** A shortest joint plan, found by breadth-first search over the joint actions, if one has at most maxSteps. */
  def shortestPlan(maxSteps: Int): Option[List[List[GroundAction]]] = {
    @tailrec def search(
        frontier: List[(Set[Atom], List[List[GroundAction]])],
        explored: Set[Set[Atom]],
        steps: Int
    ): Option[List[List[GroundAction]]] =
      frontier.collectFirst { case (state, plan) if isGoal(state) => plan.reverse } match {
        case found @ Some(_)                           => found
        case None if steps >= maxSteps || frontier.isEmpty => None
        case None =>
          val next = for {
            (state, plan) <- frontier
            joint         <- jointActions(state)
            child         <- result(state, joint).toList
            if !explored.contains(child)
          } yield (child, joint :: plan)
          val unique = next.foldLeft(List.empty[(Set[Atom], List[List[GroundAction]])]) { (acc, node) =>
            if (acc.exists(_._1 == node._1)) acc else node :: acc
          }.reverse
          search(unique, explored ++ unique.map(_._1), steps + 1)
      }

    search(List((initialState, Nil)), Set(initialState), 0)
  }

  /** The joint plan of section 18.1 (11.4 in the 3rd edition): A goes to the right baseline and hits the ball,
    * while B stays at the net.
    */
  val plan1: List[List[GroundAction]] = List(
    List(go("A", "RightBaseline", "LeftBaseline"), noOp("B")),
    List(hit("A", "RightBaseline"), noOp("B"))
  )
}
