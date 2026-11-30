package aima.core.planning

import aima.core.logic.fol.Predicate

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/**
  * An angelic description of a high-level action (section 11.3.2): when the preconditions hold, the atoms of add
  * are added and those of delete removed, while each atom of possiblyAdd may or may not be added and each atom of
  * possiblyDelete may or may not be removed (an atom in both may be added or removed). From one state it reaches a
  * set of states.
  *
  * @author Donato Meoli
  */
final case class AngelicDescription(
    precond: List[Literal],
    add: Set[Predicate] = Set.empty,
    delete: Set[Predicate] = Set.empty,
    possiblyAdd: Set[Predicate] = Set.empty,
    possiblyDelete: Set[Predicate] = Set.empty
) {
  def reach(s: State): Set[State] =
    if (!Literal.holdAll(precond, s)) Set.empty
    else {
      val certain = s -- delete ++ add
      val added   = possiblyAdd.foldLeft(Set(certain))((states, p) => states.flatMap(st => Set(st, st + p)))
      possiblyDelete.foldLeft(added)((states, p) => states.flatMap(st => Set(st, st - p)))
    }
}

/**
  * A hierarchy whose high-level actions have an optimistic description, whose reachable set includes every state
  * that some refinement reaches, and a pessimistic one, whose reachable set includes only states that some
  * refinement surely reaches.
  */
trait AngelicHierarchy extends Hierarchy {
  def optimistic(hla: HighLevelAction): AngelicDescription
  def pessimistic(hla: HighLevelAction): AngelicDescription
}

object AngelicHierarchy {

  /** The hierarchy of a library of ground refinements, with a description of each of its high-level actions. */
  def apply(
      library: List[Refinement],
      optimisticDescriptions: Map[HighLevelAction, AngelicDescription],
      pessimisticDescriptions: Map[HighLevelAction, AngelicDescription]
  ): AngelicHierarchy = new AngelicHierarchy {
    private val hierarchy = Hierarchy(library)

    def refinements(hla: HighLevelAction, state: State): List[List[PlanStep]] = hierarchy.refinements(hla, state)
    def optimistic(hla: HighLevelAction): AngelicDescription                    = optimisticDescriptions(hla)
    def pessimistic(hla: HighLevelAction): AngelicDescription                   = pessimisticDescriptions(hla)
  }
}

/**
  * <pre>
  * function ANGELIC-SEARCH(problem, hierarchy, initialPlan) returns solution or fail
  *
  *   frontier &larr; a FIFO queue with initialPlan as the only element
  *   while true do
  *     if EMPTY?(frontier) then return fail
  *     plan &larr; POP(frontier) // chooses the shallowest node in frontier
  *     if REACH<sup>+</sup>(problem.INITIAL, plan) intersects problem.GOAL then
  *       if plan is primitive then return plan // REACH<sup>+</sup> is exact for primitive plans
  *       guaranteed &larr; REACH<sup>&minus;</sup>(problem.INITIAL, plan) &cap; problem.GOAL
  *       if guaranteed &ne; { } and MAKING-PROGRESS(plan, initialPlan) then
  *         finalState &larr; any element of guaranteed
  *         return DECOMPOSE(hierarchy, problem.INITIAL, plan, finalState)
  *       hla &larr; some HLA in plan
  *       prefix,suffix &larr; the action subsequences before and after hla in plan
  *       outcome &larr; RESULT(problem.INITIAL, prefix)
  *       for each sequence in REFINEMENTS(hla, outcome, hierarchy) do
  *         frontier &larr; Insert(APPEND(prefix, sequence, suffix), frontier)
  *
  * function DECOMPOSE(hierarchy, s<sub>0</sub>, plan, s<sub>f</sub>) returns a solution
  *
  *   solution &larr; an empty plan
  *   while plan is not empty do
  *     action &larr; REMOVE-LAST(plan)
  *     s<sub>i</sub> &larr; a state in REACH<sup>&minus;</sup>(s<sub>0</sub>, plan) such that s<sub>f</sub> &isin; REACH<sup>&minus;</sup>(s<sub>i</sub>, action)
  *     problem &larr; a problem with INITIAL = s<sub>i</sub> and GOAL = s<sub>f</sub>
  *     solution &larr; APPEND(ANGELIC-SEARCH(problem, hierarchy, action), solution)
  *     s<sub>f</sub> &larr; s<sub>i</sub>
  *   return solution
  * </pre>
  *
  * Figure 11.8 (3rd edition; 11.11 in the 4th edition): a hierarchical planning algorithm that uses angelic
  * semantics to identify and commit to high-level plans that work while avoiding high-level plans that don't. The
  * goal of a problem is a test on states, so that DECOMPOSE can ask for one state exactly; MAKING-PROGRESS is false
  * when the plan is still the initial plan, which stops DECOMPOSE from calling ANGELIC-SEARCH on the same plan over
  * and over. The HLA that is refined is the first one in the plan. At top level, call ANGELIC-SEARCH with [Act] as
  * the initial plan.
  *
  * @author Donato Meoli
  */
object AngelicSearch {

  def apply(problem: PlanningProblem, hierarchy: AngelicHierarchy, initialPlan: List[PlanStep]): Option[List[Action]] =
    angelicSearch(problem.initial, problem.isGoal, hierarchy, initialPlan)

  def angelicSearch(
      initial: State,
      isGoal: State => Boolean,
      hierarchy: AngelicHierarchy,
      initialPlan: List[PlanStep]
  ): Option[List[Action]] = {

    @tailrec def search(frontier: Queue[List[PlanStep]]): Option[List[Action]] = frontier.dequeueOption match {
      case None => None
      case Some((plan, rest)) =>
        if (!reachPlus(hierarchy, initial, plan).exists(isGoal)) search(rest)
        else
          Hierarchy.splitAtFirstHLA(plan) match {
            case (primitive, Nil) => Some(primitive)
            case (prefix, fromHLA) =>
              val guaranteed = reachMinus(hierarchy, initial, plan).filter(isGoal)
              if (guaranteed.nonEmpty && makingProgress(plan, initialPlan))
                decompose(hierarchy, initial, plan, guaranteed.head)
              else
                (fromHLA, PlanningProblem.result(initial, prefix)) match {
                  case ((hla: HighLevelAction) :: suffix, Some(outcome)) =>
                    val refined = hierarchy.refinements(hla, outcome).map(sequence => prefix ++ sequence ++ suffix)
                    search(rest.enqueueAll(refined))
                  case _ => search(rest)
                }
          }
    }

    search(Queue(initialPlan))
  }

  /** DECOMPOSE: refines each step of a plan, from the last one, into a primitive plan between guaranteed states. */
  def decompose(hierarchy: AngelicHierarchy, s0: State, plan: List[PlanStep], sf: State): Option[List[Action]] = {

    @tailrec def refineLast(steps: List[PlanStep], finalState: State, solution: List[Action]): Option[List[Action]] =
      steps match {
        case Nil => Some(solution)
        case _ =>
          val action    = steps.last
          val remaining = steps.init
          reachMinus(hierarchy, s0, remaining).find(si => reachMinus(hierarchy, si, List(action)).contains(finalState)) match {
            case None => None
            case Some(si) =>
              angelicSearch(si, _ == finalState, hierarchy, List(action)) match {
                case None           => None
                case Some(subPlan) => refineLast(remaining, si, subPlan ++ solution)
              }
          }
      }

    refineLast(plan, sf, Nil)
  }

  /** REACH<sup>+</sup>(s, plan): the states the plan may reach, by the optimistic descriptions of its HLAs. */
  def reachPlus(hierarchy: AngelicHierarchy, s: State, plan: List[PlanStep]): Set[State] =
    reach(Set(s), plan, hla => hierarchy.optimistic(hla))

  /** REACH<sup>&minus;</sup>(s, plan): the states the plan surely reaches, by the pessimistic descriptions. */
  def reachMinus(hierarchy: AngelicHierarchy, s: State, plan: List[PlanStep]): Set[State] =
    reach(Set(s), plan, hla => hierarchy.pessimistic(hla))

  def makingProgress(plan: List[PlanStep], initialPlan: List[PlanStep]): Boolean = plan != initialPlan

  private def reach(
      states: Set[State],
      plan: List[PlanStep],
      description: HighLevelAction => AngelicDescription
  ): Set[State] =
    plan.foldLeft(states) { (reached, step) =>
      step match {
        case a: Action            => reached.filter(a.isApplicable).map(a.result)
        case hla: HighLevelAction => reached.flatMap(description(hla).reach)
      }
    }
}
