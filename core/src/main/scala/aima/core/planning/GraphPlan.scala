package aima.core.planning

import scala.annotation.tailrec

/**
  * A step of an action level of a planning graph: a ground action, or the persistence action (no-op) of a literal,
  * whose only precondition and effect is the literal itself.
  */
sealed trait GraphStep {
  def precond: Set[Literal]
  def effect: Set[Literal]
}

final case class Persistence(literal: Literal) extends GraphStep {
  def precond: Set[Literal] = Set(literal)
  def effect: Set[Literal]  = Set(literal)
}

final case class GraphAction(action: Action, precond: Set[Literal], effect: Set[Literal]) extends GraphStep

/**
  * A planning graph (section 10.3 of the 3rd edition; the 4th edition only mentions it): the literal levels
  * S<sub>0</sub>, ..., S<sub>n</sub> with their mutex links, and the action levels A<sub>0</sub>, ...,
  * A<sub>n-1</sub> with theirs. S<sub>0</sub> holds the literals of the initial state on the fluents (a negative
  * literal for each fluent that does not hold); A<sub>i</sub> holds the persistence actions of the literals of
  * S<sub>i</sub> and the actions whose preconditions are in S<sub>i</sub> and are not mutex there; S<sub>i+1</sub>
  * holds the effects of the actions of A<sub>i</sub>. A mutex link is a pair (a set of two elements).
  *
  * Two actions are mutex for inconsistent effects (an effect of one negates an effect of the other), interference
  * (an effect of one negates a precondition of the other) or competing needs (a precondition of one is mutex with a
  * precondition of the other); two literals are mutex if one is the negation of the other, or for inconsistent
  * support (each action achieving one is mutex with each action achieving the other).
  *
  * @author Donato Meoli
  */
final case class PlanningGraph(
    problem: PlanningProblem,
    literals: Vector[Set[Literal]],
    literalMutexes: Vector[Set[Set[Literal]]],
    actions: Vector[List[GraphStep]],
    actionMutexes: Vector[Set[Set[GraphStep]]]
) {

  def numLevels: Int = literals.size

  def last: Int = numLevels - 1

  def isMutex(level: Int, l1: Literal, l2: Literal): Boolean = literalMutexes(level).contains(Set(l1, l2))

  /** Whether the goals are all in S<sub>level</sub>, with no mutex between two of them. */
  def nonMutexGoals(goals: List[Literal], level: Int): Boolean =
    goals.forall(literals(level).contains) && PlanningGraph.pairs(goals).forall {
      case (g1, g2) => !isMutex(level, g1, g2)
    }

  /** Whether the last two literal levels are identical, with the same mutexes. */
  def leveledOff: Boolean =
    numLevels > 1 && literals(last) == literals(last - 1) && literalMutexes(last) == literalMutexes(last - 1)

  /** EXPAND-GRAPH: the graph with the action level A<sub>n</sub> and the literal level S<sub>n+1</sub>. */
  def expand: PlanningGraph = {
    val s = literals(last)

    def mutex(l1: Literal, l2: Literal): Boolean = isMutex(last, l1, l2)

    val persistence: List[GraphStep] = problem.fluents
      .flatMap(f => List(Literal(f), Literal(f, positive = false)))
      .filter(s.contains)
      .map(Persistence)
    val applicable: List[GraphStep] = problem.groundActions.flatMap { a =>
      val pre = problem.fluentPrecond(a)
      if (pre.forall(s.contains) && PlanningGraph.pairs(pre).forall { case (p, q) => !mutex(p, q) })
        List(GraphAction(a, pre.toSet, problem.fluentEffect(a).toSet))
      else Nil
    }
    val steps = persistence ++ applicable

    def negates(ls1: Set[Literal], ls2: Set[Literal]): Boolean = ls1.exists(l => ls2.contains(!l))
    val stepMutexes: Set[Set[GraphStep]] = PlanningGraph
      .pairs(steps)
      .collect {
        case (a1, a2)
            if negates(a1.effect, a2.effect) || negates(a1.effect, a2.precond) || negates(a2.effect, a1.precond) ||
              a1.precond.exists(p => a2.precond.exists(q => mutex(p, q))) =>
          Set(a1, a2)
      }
      .toSet

    val next      = steps.flatMap(_.effect.toList).distinct
    val achievers = next.map(l => l -> steps.filter(_.effect.contains(l))).toMap
    val nextMutexes: Set[Set[Literal]] = PlanningGraph
      .pairs(next)
      .collect {
        case (l1, l2)
            if l1 == !l2 || achievers(l1).forall(a1 => achievers(l2).forall(a2 => stepMutexes.contains(Set(a1, a2)))) =>
          Set(l1, l2)
      }
      .toSet

    copy(
      literals = literals :+ next.toSet,
      literalMutexes = literalMutexes :+ nextMutexes,
      actions = actions :+ steps,
      actionMutexes = actionMutexes :+ stepMutexes
    )
  }
}

object PlanningGraph {

  /** INITIAL-PLANNING-GRAPH: the graph with the level S<sub>0</sub> only. */
  def apply(problem: PlanningProblem): PlanningGraph =
    PlanningGraph(
      problem,
      Vector(problem.literals(problem.initial)),
      Vector(Set.empty[Set[Literal]]),
      Vector.empty[List[GraphStep]],
      Vector.empty[Set[Set[GraphStep]]]
    )

  /** The unordered pairs of distinct positions of a list. */
  def pairs[A](xs: List[A]): List[(A, A)] = xs.tails.toList.flatMap {
    case head :: tail => tail.map(head -> _)
    case Nil          => Nil
  }
}

/**
  * <pre>
  * function GRAPHPLAN(problem) returns solution or failure
  *   graph &larr; INITIAL-PLANNING-GRAPH(problem)
  *   goals &larr; CONJUNCTS(problem.GOAL)
  *   nogoods &larr; an empty hash table
  *   for t<sub>l</sub> = 0 to &infin; do
  *     if goals all non-mutex in S<sub>t</sub> of graph then
  *       solution &larr; EXTRACT-SOLUTION(graph, goals, NUMLEVELS(graph), nogoods)
  *       if solution &ne; failure then return solution
  *     if graph and nogoods have both leveled off then return failure
  *     graph &larr; EXPAND-GRAPH(graph, problem)
  * </pre>
  *
  * Figure 10.9 (3rd edition; the 4th edition describes Graphplan in section 11.2.4 without pseudocode).
  *
  * EXTRACT-SOLUTION is the backward search of section 10.3.2: to achieve the goals at level S<sub>i</sub> it chooses
  * a set of non-mutex actions of A<sub>i-1</sub> achieving all of them (a goal already achieved by a chosen action
  * takes no other one, and persistence actions come first), and recurses on their preconditions at S<sub>i-1</sub>;
  * at S<sub>0</sub> the goals hold in the initial state. A failure records the goals of its level as a nogood, and
  * the nogoods stay valid when the graph grows, since its levels do not change. The nogoods have leveled off when
  * a failed extraction on a leveled-off graph leaves as many nogoods at its last level as the one before.
  *
  * The solution is the sequence of the sets of actions of each level, without the persistence actions; the actions
  * of a set are not mutex, so any order of them is a step of a total-order plan, which [[GraphPlan.linearize]]
  * builds (the Linearize of aima-python). The static literals of the goal either hold in the initial state, and
  * then they are ignored, or never do.
  *
  * @author Donato Meoli
  */
object GraphPlan {

  type Nogoods = Set[(Int, Set[Literal])]

  def apply(problem: PlanningProblem): Option[List[List[Action]]] = {
    val goals = problem.fluentGoal

    @tailrec def loop(graph: PlanningGraph, nogoods: Nogoods, previous: Option[Int]): Option[List[List[Action]]] = {
      val t = graph.last
      val (solution, updated) =
        if (graph.nonMutexGoals(goals, t)) extractSolution(graph, goals.toSet, t, nogoods) else (None, nogoods)
      solution match {
        case Some(plan) => Some(plan)
        case None =>
          val count = updated.count(_._1 == t)
          if (graph.leveledOff && previous.contains(count)) None
          else loop(graph.expand, updated, if (graph.leveledOff) Some(count) else None)
      }
    }

    if (problem.staticGoalHolds) loop(PlanningGraph(problem), Set.empty, None) else None
  }

  /** A total-order plan from the solution of GRAPHPLAN. */
  def plan(problem: PlanningProblem): Option[List[Action]] = apply(problem).flatMap(linearize(problem, _))

  /** EXTRACT-SOLUTION(graph, goals, level, nogoods): the plan up to the level, and the updated nogoods. */
  def extractSolution(
      graph: PlanningGraph,
      goals: Set[Literal],
      level: Int,
      nogoods: Nogoods
  ): (Option[List[List[Action]]], Nogoods) =
    if (level == 0) (if (goals.subsetOf(graph.literals(0))) Some(Nil) else None, nogoods)
    else if (nogoods.contains((level, goals))) (None, nogoods)
    else {
      val steps   = graph.actions(level - 1)
      val mutexes = graph.actionMutexes(level - 1)

      def choose(remaining: List[Literal], chosen: List[GraphStep]): LazyList[List[GraphStep]] = remaining match {
        case Nil                                                    => LazyList(chosen)
        case goal :: rest if chosen.exists(_.effect.contains(goal)) => choose(rest, chosen)
        case goal :: rest =>
          LazyList
            .from(steps)
            .filter(a => a.effect.contains(goal) && chosen.forall(b => !mutexes.contains(Set(a, b))))
            .flatMap(a => choose(rest, a :: chosen))
      }

      @tailrec def tryEach(sets: LazyList[List[GraphStep]], ng: Nogoods): (Option[List[List[Action]]], Nogoods) =
        if (sets.isEmpty) (None, ng + ((level, goals)))
        else {
          val chosen = sets.head
          extractSolution(graph, chosen.flatMap(_.precond).toSet, level - 1, ng) match {
            case (Some(plan), updated) =>
              (Some(plan :+ chosen.reverse.collect { case GraphAction(a, _, _) => a }), updated)
            case (None, updated) => tryEach(sets.tail, updated)
          }
        }

      tryEach(choose(goals.toList.sortBy(_.toString), Nil), nogoods)
    }

  /** The total-order plan that executes the sets of actions in turn, each in the first order applicable. */
  def linearize(problem: PlanningProblem, levels: List[List[Action]]): Option[List[Action]] =
    levels
      .foldLeft(Option((problem.initial, List.empty[Action]))) { (acc, level) =>
        acc.flatMap {
          case (s, plan) =>
            level.permutations
              .flatMap(perm => PlanningProblem.result(s, perm).map(next => (next, plan ++ perm)))
              .nextOption()
        }
      }
      .map(_._2)
}
