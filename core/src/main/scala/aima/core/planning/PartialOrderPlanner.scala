package aima.core.planning

import scala.annotation.tailrec

/** A step of a partial-order plan: its preconditions and effects on the fluents, and its ground action (none for
  * Start and Finish).
  */
final case class POPStep(precond: List[Literal], effect: List[Literal], action: Option[Action]) {
  override def toString: String = action.fold("Start/Finish")(_.toString)
}

/** A causal link from --literal--&gt; to: the step from achieves the literal for the step to. */
final case class CausalLink(from: Int, literal: Literal, to: Int)

/**
  * A partial-order plan (section 10.4.4 of the 3rd edition; 11.2.4 in the 4th edition): the steps by identifier
  * (0 is Start, 1 is Finish), the ordering constraints (a, b) for a &prec; b, the causal links and the open
  * preconditions, each with the step that needs it.
  */
final case class PartialOrderPlan(
    steps: Map[Int, POPStep],
    orderings: Set[(Int, Int)],
    links: Set[CausalLink],
    open: List[(Literal, Int)]
) {

  /** The actions in a total order consistent with the orderings: the ready step of lowest identifier first. */
  def linearize: List[Action] = {
    @tailrec def loop(done: Set[Int], remaining: Set[Int], acc: List[Action]): List[Action] =
      if (remaining.isEmpty) acc.reverse
      else {
        val n = remaining.filter(x => orderings.forall { case (a, b) => b != x || done.contains(a) }).min
        loop(done + n, remaining - n, steps(n).action.fold(acc)(_ :: acc))
      }

    loop(Set(PartialOrderPlanner.Start), steps.keySet - PartialOrderPlanner.Start, Nil)
  }
}

/**
  * Partial-order planning (section 10.4.4 of the 3rd edition; 11.2.4 in the 4th edition): a search in the space of
  * partial-order plans, from the plan with the steps Start, whose effects are the literals of the initial state on
  * the fluents, and Finish, whose preconditions are the goal, with Start &prec; Finish. A successor picks an open
  * precondition p of a step B and an action A achieving it, a step already in the plan that B does not precede or a
  * new step (with Start &prec; A &prec; Finish and its preconditions open), and adds the causal link A --p--&gt; B
  * and the ordering A &prec; B; then it resolves every threat, a step C with the effect &not;q that may come between
  * the ends of a link A --q--&gt; B, by demotion (C &prec; A) or promotion (B &prec; C), keeping the orderings
  * acyclic. A plan with no open precondition is a solution.
  *
  * The search is a depth-first one, bounded by the number of steps beyond Start and Finish and iterated on the
  * bound from 0 (so the plan has as few steps as possible); it picks the open precondition with the fewest
  * achievers, a least-commitment choice that takes the forced ones first, and tries the steps already in the plan
  * before the new ones. The ground actions bind all the variables, so the plan needs no binding constraints. This
  * follows the PartialOrderPlanner of aima-python, written anew on immutable plans.
  *
  * @author Donato Meoli
  */
object PartialOrderPlanner {

  val Start: Int  = 0
  val Finish: Int = 1

  /** A total-order plan from a partial-order plan of at most maxSteps steps beyond Start and Finish. */
  def apply(problem: PlanningProblem, maxSteps: Int = 10): Option[List[Action]] =
    plan(problem, maxSteps).map(_.linearize)

  /** A partial-order plan of at most maxSteps steps beyond Start and Finish. */
  def plan(problem: PlanningProblem, maxSteps: Int): Option[PartialOrderPlan] = {
    val actions = problem.groundActions.map(a => POPStep(problem.fluentPrecond(a), problem.fluentEffect(a), Some(a)))
    val initial = PartialOrderPlan(
      Map(
        Start  -> POPStep(Nil, problem.literals(problem.initial).toList, None),
        Finish -> POPStep(problem.fluentGoal, Nil, None)
      ),
      Set(Start -> Finish),
      Set.empty,
      problem.fluentGoal.map(_ -> Finish)
    )

    @tailrec def iterate(limit: Int): Option[PartialOrderPlan] =
      if (limit > maxSteps) None
      else
        search(initial, actions, limit) match {
          case found @ Some(_) => found
          case None            => iterate(limit + 1)
        }

    if (problem.staticGoalHolds) iterate(0) else None
  }

  /** Whether x &prec; y follows from the orderings. */
  def precedes[A](orderings: Set[(A, A)], x: A, y: A): Boolean = {
    def successors(n: A): List[A] = orderings.toList.collect { case (a, b) if a == n => b }

    @tailrec def reach(stack: List[A], visited: Set[A]): Boolean = stack match {
      case Nil                              => false
      case n :: _ if n == y                 => true
      case n :: rest if visited.contains(n) => reach(rest, visited)
      case n :: rest                        => reach(successors(n) ++ rest, visited + n)
    }
    reach(List(x), Set.empty)
  }

  /** The orderings with x &prec; y, if they stay consistent (acyclic). */
  def addOrdering[A](orderings: Set[(A, A)], x: A, y: A): Option[Set[(A, A)]] =
    if (x == y || precedes(orderings, y, x)) None else Some(orderings + (x -> y))

  /** The first threat to a causal link, with the threatening step. */
  def threat(
      steps: Map[Int, POPStep],
      orderings: Set[(Int, Int)],
      links: Set[CausalLink]
  ): Option[(CausalLink, Int)] =
    links.toList
      .sortBy(link => (link.from, link.to, link.literal.toString))
      .iterator
      .flatMap { link =>
        steps.toList.sortBy(_._1).collect {
          case (c, step)
              if c != link.from && c != link.to && step.effect.contains(!link.literal) &&
                !precedes(orderings, c, link.from) && !precedes(orderings, link.to, c) =>
            (link, c)
        }
      }
      .nextOption()

  /** The orderings that resolve all the threats, by demotion or promotion of each threatening step. */
  def resolveThreats(
      steps: Map[Int, POPStep],
      orderings: Set[(Int, Int)],
      links: Set[CausalLink]
  ): LazyList[Set[(Int, Int)]] =
    threat(steps, orderings, links) match {
      case None => LazyList(orderings)
      case Some((link, c)) =>
        LazyList(addOrdering(orderings, c, link.from), addOrdering(orderings, link.to, c)).flatMap {
          case Some(resolved) => resolveThreats(steps, resolved, links)
          case None           => LazyList.empty[Set[(Int, Int)]]
        }
    }

  /** The achievers of an open precondition: a step of the plan (Left) or a new step (Right). */
  private def achievers(
      plan: PartialOrderPlan,
      actions: List[POPStep],
      limit: Int,
      literal: Literal,
      need: Int
  ): List[Either[Int, POPStep]] = {
    val existing: List[Either[Int, POPStep]] = plan.steps.toList.sortBy(_._1).collect {
      case (s, step) if s != need && step.effect.contains(literal) && !precedes(plan.orderings, need, s) => Left(s)
    }
    val added: List[Either[Int, POPStep]] =
      if (plan.steps.size - 2 < limit) actions.filter(_.effect.contains(literal)).map(Right(_)) else Nil
    existing ++ added
  }

  private def search(plan: PartialOrderPlan, actions: List[POPStep], limit: Int): Option[PartialOrderPlan] =
    if (plan.open.isEmpty) Some(plan)
    else {
      val i = plan.open.indices.minBy { j =>
        val (l, n) = plan.open(j)
        achievers(plan, actions, limit, l, n).size
      }
      val (literal, need) = plan.open(i)
      val rest            = plan.open.patch(i, Nil, 1)

      achievers(plan, actions, limit, literal, need).iterator.map { achiever =>
        val (s, steps, open, orderings) = achiever match {
          case Left(existing) => (existing, plan.steps, rest, Option(plan.orderings))
          case Right(step) =>
            val id = plan.steps.keys.max + 1
            (
              id,
              plan.steps.updated(id, step),
              rest ++ step.precond.map(_ -> id),
              addOrdering(plan.orderings, Start, id).flatMap(addOrdering(_, id, Finish))
            )
        }
        val links = plan.links + CausalLink(s, literal, need)
        orderings.flatMap(addOrdering(_, s, need)).flatMap { linked =>
          resolveThreats(steps, linked, links).iterator
            .map(resolved => search(PartialOrderPlan(steps, resolved, links, open), actions, limit))
            .collectFirst { case Some(found) => found }
        }
      }.collectFirst { case Some(found) => found }
    }
}
