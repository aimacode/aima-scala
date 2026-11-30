package aima.core.planning

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/**
  * <pre>
  * Refinement(Go(Home, SFO),
  *   STEPS: [Drive(Home, SFOLongTermParking),
  *           Shuttle(SFOLongTermParking, SFO)] )
  * Refinement(Go(Home, SFO),
  *   STEPS: [Taxi(Home, SFO)] )
  *
  * Refinement(Navigate([a, b], [x, y]),
  *   PRECOND: a = x &and; b = y
  *   STEPS: [ ] )
  * Refinement(Navigate([a, b], [x, y]),
  *   PRECOND: Connected([a, b], [a &minus; 1, b])
  *   STEPS: [Left, Navigate([a &minus; 1, b], [x, y])] )
  * Refinement(Navigate([a, b], [x, y]),
  *   PRECOND: Connected([a, b], [a + 1, b])
  *   STEPS: [Right, Navigate([a + 1, b], [x, y])] )
  * ...
  * </pre>
  *
  * Figure 11.4 (3rd edition; 11.7 in the 4th edition): definitions of possible refinements for two high-level
  * actions. A refinement replaces a ground high-level action with a sequence of steps, when its preconditions hold
  * in the state where the high-level action starts.
  *
  * @author Donato Meoli
  */
final case class Refinement(hla: HighLevelAction, precond: List[Literal], steps: List[PlanStep])

/**
  * A hierarchy: REFINEMENTS(hla, outcome, hierarchy), the sequences of steps that refine a high-level action in a
  * state. A recursive hierarchy, such as the one of Navigate, is better written as a function of the arguments of
  * the high-level action than as a list of ground refinements.
  */
trait Hierarchy {
  def refinements(hla: HighLevelAction, state: State): List[List[PlanStep]]
}

object Hierarchy {

  /** The hierarchy of a library of ground refinements, tried in the order of the library. */
  def apply(library: List[Refinement]): Hierarchy = new Hierarchy {
    def refinements(hla: HighLevelAction, state: State): List[List[PlanStep]] =
      library.filter(r => r.hla == hla && Literal.holdAll(r.precond, state)).map(_.steps)
  }

  /** The prefix of primitive actions of a plan, and the rest of the plan from its first high-level action. */
  def splitAtFirstHLA(plan: List[PlanStep]): (List[Action], List[PlanStep]) = {
    val (prefix, rest) = plan.span {
      case _: Action          => true
      case _: HighLevelAction => false
    }
    (prefix.collect { case a: Action => a }, rest)
  }
}

/**
  * <pre>
  * function HIERARCHICAL-SEARCH(problem, hierarchy) returns a solution or failure
  *
  *   frontier &larr; a FIFO queue with [Act] as the only element
  *   while true do
  *     if IS-EMPTY(frontier) then return failure
  *     plan &larr; POP(frontier) // chooses the shallowest plan in frontier
  *     hla &larr; the first HLA in plan, or null if none
  *     prefix,suffix &larr; the action subsequences before and after hla in plan
  *     outcome &larr; RESULT(problem.INITIAL, prefix)
  *     if hla is null then // so plan is primitive and outcome is its result
  *       if problem.IS-GOAL(outcome) then return plan
  *     else for each sequence in REFINEMENTS(hla, outcome, hierarchy) do
  *       add APPEND(prefix, sequence, suffix) to frontier
  * </pre>
  *
  * Figure 11.5 (3rd edition; 11.8 in the 4th edition): a breadth-first implementation of hierarchical forward
  * planning search. The initial plan is [Act] by default; a plan whose prefix cannot be executed from the initial
  * state is dropped. Like the book's algorithm, the search may not terminate on a recursive hierarchy when no
  * refinement reaches the goal.
  *
  * @author Donato Meoli
  */
object HierarchicalSearch {

  val Act: HighLevelAction = HighLevelAction("Act")

  def apply(
      problem: PlanningProblem,
      hierarchy: Hierarchy,
      initialPlan: List[PlanStep] = List(Act)
  ): Option[List[Action]] = search(problem, hierarchy, Queue(initialPlan))

  @tailrec private def search(
      problem: PlanningProblem,
      hierarchy: Hierarchy,
      frontier: Queue[List[PlanStep]]
  ): Option[List[Action]] = frontier.dequeueOption match {
    case None => None
    case Some((plan, rest)) =>
      val (prefix, fromHLA) = Hierarchy.splitAtFirstHLA(plan)
      (problem.result(problem.initial, prefix), fromHLA) match {
        case (None, _) => search(problem, hierarchy, rest)
        case (Some(outcome), Nil) =>
          if (problem.isGoal(outcome)) Some(prefix) else search(problem, hierarchy, rest)
        case (Some(outcome), (hla: HighLevelAction) :: suffix) =>
          val refined = hierarchy.refinements(hla, outcome).map(sequence => prefix ++ sequence ++ suffix)
          search(problem, hierarchy, rest.enqueueAll(refined))
        case (Some(_), (_: Action) :: _) => search(problem, hierarchy, rest) // never: the prefix takes every action
      }
  }
}
