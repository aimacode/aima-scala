package aima.core.search.local

import aima.core.search.Problem
import scala.math.Ordering.Double.TotalOrdering

import scala.annotation.tailrec
import scala.util.Random

/**
  * Stochastic hill climbing (section 4.1.1 of the 3rd and 4th edition; no pseudocode in the book), as aima-python's
  * stochastic_hill_climbing: it chooses at random among the uphill moves, rather than the steepest one as
  * [[HillClimbing]] does, and stops when there is none.
  *
  * @author Donato Meoli
  */
object StochasticHillClimbing {

  def apply[State, Action](stateToValue: State => Double)(problem: Problem[State, Action], random: Random): State = {
    @tailrec def climb(current: State): State = {
      val value = stateToValue(current)
      LocalSearch.successors(problem, current).filter(s => stateToValue(s) > value) match {
        case Nil    => current
        case uphill => climb(uphill(random.nextInt(uphill.size)))
      }
    }
    climb(problem.initialState)
  }
}

/**
  * First-choice hill climbing (section 4.1.1 of the 3rd and 4th edition; no pseudocode in the book), as aima-python's
  * first_choice_hill_climbing: it generates successors at random until one is better than the current state, which
  * is good when a state has very many successors, and stops after tries successors none of which is better.
  *
  * @author Donato Meoli
  */
object FirstChoiceHillClimbing {

  def apply[State, Action](
      stateToValue: State => Double
  )(problem: Problem[State, Action], random: Random, tries: Int = 100): State = {
    @tailrec def climb(current: State): State =
      LocalSearch.successors(problem, current) match {
        case Nil => current
        case neighbors =>
          val value = stateToValue(current)
          val better =
            Iterator.fill(tries)(neighbors(random.nextInt(neighbors.size))).find(s => stateToValue(s) > value)
          better match {
            case Some(state) => climb(state)
            case None        => current
          }
      }
    climb(problem.initialState)
  }
}

/**
  * Random-restart hill climbing (section 4.1.1 of the 3rd and 4th edition; no pseudocode in the book), as
  * aima-python's random_restart_hill_climbing: [[HillClimbing]] from restarts random initial states, returning the
  * best state found (the first one, among states of the same value).
  *
  * @author Donato Meoli
  */
object RandomRestartHillClimbing {

  def apply[State, Action](stateToValue: State => Double)(
      problem: Problem[State, Action],
      randomState: Random => State,
      random: Random,
      restarts: Int = 10
  ): State =
    List
      .fill(math.max(restarts, 1))(randomState(random))
      .map(initial => HillClimbing(stateToValue)(LocalSearch.from(problem, initial)))
      .maxBy(stateToValue)
}

/**
  * Local beam search (section 4.1.3 of the 3rd and 4th edition; no pseudocode in the book), as aima-python's
  * local_beam_search: it keeps k states, and at each step it generates all their successors and keeps the k best,
  * until the best successor is no better than the best state kept, or after maxIterations steps; it returns the best
  * state kept. The k states start all from the initial state of the problem, or from the given states.
  *
  * @author Donato Meoli
  */
object LocalBeamSearch {

  def apply[State, Action](
      stateToValue: State => Double
  )(problem: Problem[State, Action], k: Int, maxIterations: Int = 1000): State =
    fromStates(stateToValue)(problem, List.fill(k)(problem.initialState), maxIterations)

  def fromStates[State, Action](
      stateToValue: State => Double
  )(problem: Problem[State, Action], initialStates: List[State], maxIterations: Int = 1000): State = {
    val k = initialStates.size

    @tailrec def loop(current: List[State], i: Int): List[State] =
      if (i >= maxIterations) current
      else
        current.flatMap(LocalSearch.successors(problem, _)) match {
          case Nil => current
          case neighbors =>
            val best = neighbors.sortBy(s => -stateToValue(s)).take(k)
            if (stateToValue(best.head) <= current.map(stateToValue).max) current else loop(best, i + 1)
        }

    loop(initialStates, 0).maxBy(stateToValue)
  }
}

private[local] object LocalSearch {

  def successors[State, Action](problem: Problem[State, Action], state: State): List[State] =
    problem.actions(state).map(problem.result(state, _))

  /** The problem with another initial state. */
  def from[State, Action](problem: Problem[State, Action], state: State): Problem[State, Action] =
    new Problem[State, Action] {
      def initialState: State                                          = state
      def isGoalState(s: State): Boolean                               = problem.isGoalState(s)
      def actions(s: State): List[Action]                              = problem.actions(s)
      def result(s: State, a: Action): State                           = problem.result(s, a)
      def stepCost(s: State, a: Action, childPrime: State): Int        = problem.stepCost(s, a, childPrime)
    }
}
