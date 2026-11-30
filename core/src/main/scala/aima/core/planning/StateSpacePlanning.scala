package aima.core.planning

import aima.core.search.Problem
import scala.math.Ordering.Double.TotalOrdering

import scala.annotation.tailrec
import scala.collection.immutable.TreeSet

/**
  * Heuristics for planning from relaxed problems (section 10.2.3 of the 3rd edition; 11.3 in the 4th edition).
  *
  * The ignore-preconditions heuristic counts the goal literals that do not hold, i.e., the number of steps when
  * every action achieves one goal literal and has no preconditions (not admissible when an action achieves several
  * of them). The ignore-delete-lists relaxation lets an action add all its effect literals, positive and negative,
  * without removing any: the reachable literals only grow, level after level, as in a planning graph without mutex
  * links (section 10.3.1). The level of a literal is the first level where it appears; the max-level heuristic
  * (the largest level of a goal literal) is admissible, the level-sum heuristic (the sum of the levels) is not, but
  * it is often more accurate. A goal literal that never appears makes them infinite.
  *
  * @author Donato Meoli
  */
object RelaxedPlanning {

  /** The level of each literal reachable from the start literals, ignoring the delete lists. */
  def levels(problem: PlanningProblem, start: Set[Literal]): Map[Literal, Int] = {
    val actions = problem.groundActions.map(a => (problem.fluentPrecond(a), problem.fluentEffect(a)))

    @tailrec def loop(reached: Map[Literal, Int], k: Int): Map[Literal, Int] = {
      val added = actions
        .collect { case (pre, effect) if pre.forall(reached.contains) => effect }
        .flatten
        .filterNot(reached.contains)
        .distinct
      if (added.isEmpty) reached else loop(reached ++ added.map(_ -> k), k + 1)
    }

    loop(start.map(_ -> 0).toMap, 1)
  }

  private def level(levels: Map[Literal, Int], goal: Literal): Double =
    levels.get(goal).fold(Double.PositiveInfinity)(_.toDouble)

  def maxLevel(levels: Map[Literal, Int], goals: Iterable[Literal]): Double =
    goals.foldLeft(0.0)((h, g) => math.max(h, level(levels, g)))

  def levelSum(levels: Map[Literal, Int], goals: Iterable[Literal]): Double =
    goals.foldLeft(0.0)((h, g) => h + level(levels, g))

  def ignorePreconditions(literals: Set[Literal], goals: Iterable[Literal]): Double =
    goals.count(g => !literals.contains(g)).toDouble
}

/**
  * A* search (section 3.5.2 of the 3rd edition; 3.5.2 in the 4th edition) over a planning search problem: a
  * priority queue ordered by f = g + h and then by insertion, and a table of the lowest path cost reached for each
  * state. A node is skipped when a cheaper path to its state has been found since it was queued, and a child with
  * an infinite heuristic value is never queued.
  *
  * @author Donato Meoli
  */
object PlanningSearch {

  def aStar[S](problem: Problem[S, Action], h: S => Double): Option[List[Action]] = {
    type Entry = (Double, Long, S, Int, List[Action]) // f, insertion, state, g, reversed plan

    val ordering: Ordering[Entry] = Ordering.by[Entry, (Double, Long)](entry => (entry._1, entry._2))

    @tailrec def loop(frontier: TreeSet[Entry], reached: Map[S, Int], counter: Long): Option[List[Action]] =
      frontier.headOption match {
        case None => None
        case Some(entry @ (_, _, s, g, plan)) =>
          val rest = frontier - entry
          if (problem.isGoalState(s)) Some(plan.reverse)
          else if (reached.get(s).exists(_ < g)) loop(rest, reached, counter)
          else {
            val (updatedFrontier, updatedReached, updatedCounter) =
              problem.actions(s).foldLeft((rest, reached, counter)) {
                case ((fr, re, c), action) =>
                  val child  = problem.result(s, action)
                  val gChild = g + problem.stepCost(s, action, child)
                  if (re.get(child).exists(_ <= gChild)) (fr, re, c)
                  else {
                    val hChild = h(child)
                    if (hChild.isPosInfinity) (fr, re.updated(child, gChild), c)
                    else (fr + ((gChild + hChild, c, child, gChild, action :: plan)), re.updated(child, gChild), c + 1)
                  }
              }
            loop(updatedFrontier, updatedReached, updatedCounter)
          }
      }

    val start = problem.initialState
    loop(TreeSet((h(start), 0L, start, 0, List.empty[Action]))(ordering), Map(start -> 0), 1L)
  }
}

/**
  * Forward (progression) state-space search for planning (section 10.2.1 of the 3rd edition; 11.2.1 in the 4th
  * edition) as a search problem: the states are those of the planning problem, the actions of a state are the
  * applicable ground actions, each of cost 1. Its heuristic is the max-level of the goal over the literals
  * reachable from the state ignoring the delete lists, so that A* finds a shortest plan; [[ForwardPlanner]] is the
  * breadth-first search of the same space.
  *
  * @author Donato Meoli
  */
final class ForwardPlan(val planningProblem: PlanningProblem) extends Problem[State, Action] {

  def initialState: State = planningProblem.initial

  def isGoalState(state: State): Boolean = planningProblem.isGoal(state)

  def actions(state: State): List[Action] = planningProblem.groundActions.filter(_.isApplicable(state))

  def result(state: State, action: Action): State = action.result(state)

  def stepCost(state: State, action: Action, childPrime: State): Int = 1

  def h(state: State): Double =
    RelaxedPlanning.maxLevel(
      RelaxedPlanning.levels(planningProblem, planningProblem.literals(state)),
      planningProblem.fluentGoal
    )
}

object ForwardPlan {

  /** A shortest plan, by A* with the max-level heuristic. */
  def search(problem: PlanningProblem): Option[List[Action]] =
    if (problem.staticGoalHolds) {
      val forward = new ForwardPlan(problem)
      PlanningSearch.aStar[State](forward, forward.h)
    } else None
}

/**
  * Backward (regression) relevant-states search for planning (section 10.2.2 of the 3rd edition; 11.2.2 in the 4th
  * edition) as a search problem: a state is a subgoal, a set of literals on the fluents, starting from the goal; the
  * actions of a subgoal g are the relevant and consistent ones, which achieve a literal of g and negate none, and
  * the regression of g through a is g' = (g - EFFECT(a)) &cup; PRECOND(a), dropped when it holds a literal and its
  * negation. A subgoal is a goal of the search when its literals hold in the initial state. The heuristic is the
  * max-level of the subgoal over the literals reachable from the initial state ignoring the delete lists, computed
  * once. The plan is the reverse of the path found.
  *
  * @author Donato Meoli
  */
final class BackwardPlan(val planningProblem: PlanningProblem) extends Problem[Set[Literal], Action] {

  private val initialLiterals = planningProblem.literals(planningProblem.initial)

  private lazy val levels = RelaxedPlanning.levels(planningProblem, initialLiterals)

  def initialState: Set[Literal] = planningProblem.fluentGoal.toSet

  def isGoalState(subgoal: Set[Literal]): Boolean = subgoal.subsetOf(initialLiterals)

  def actions(subgoal: Set[Literal]): List[Action] = planningProblem.groundActions.filter { a =>
    val effect = planningProblem.fluentEffect(a)
    effect.exists(subgoal.contains) && !effect.exists(l => subgoal.contains(!l)) && {
      val regressed = result(subgoal, a)
      !regressed.exists(l => regressed.contains(!l))
    }
  }

  def result(subgoal: Set[Literal], action: Action): Set[Literal] =
    subgoal -- planningProblem.fluentEffect(action) ++ planningProblem.fluentPrecond(action)

  def stepCost(subgoal: Set[Literal], action: Action, childPrime: Set[Literal]): Int = 1

  def h(subgoal: Set[Literal]): Double = RelaxedPlanning.maxLevel(levels, subgoal)
}

object BackwardPlan {

  /** A shortest plan, by A* with the max-level heuristic, in the order of execution. */
  def search(problem: PlanningProblem): Option[List[Action]] =
    if (problem.staticGoalHolds) {
      val backward = new BackwardPlan(problem)
      PlanningSearch.aStar[Set[Literal]](backward, backward.h).map(_.reverse)
    } else None
}
