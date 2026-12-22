package aima.core.search.csp

import scala.annotation.tailrec
import scala.util.Random

/**
  * <pre>
  * function MIN-CONFLICTS(csp, max_steps) returns a solution or failure
  *   inputs: csp, a constraint satisfaction problem
  *           max_steps, the number of steps allowed before giving up
  *
  *   current &larr; an initial complete assignment for csp
  *   for i = 1 to max_steps do
  *     if current is a solution for csp then return current
  *     var &larr; a randomly chosen conflicted variable from csp.VARIABLES
  *     value &larr; the value v for var that minimizes CONFLICTS(csp, var, v, current)
  *     set var = value in current
  *   return failure
  * </pre>
  *
  * Figure 6.8 (3rd edition; 6.9 in the 4th edition).
  *
  * The initial assignment is the greedy one, which gives each variable in turn a value with the fewest conflicts
  * with the variables before it; ties between values are broken at random.
  *
  * @author Donato Meoli
  */
object MinConflicts {

  /** The value v of the variable that minimizes CONFLICTS(csp, var, v, current), ties broken at random. */
  def minConflictsValue[Var, Value](csp: CSP[Var, Value], variable: Var, current: Map[Var, Value], random: Random)
      : Value = {
    val conflicts = csp.domainOf(variable).map(value => (value, csp.conflicts(variable, value, current)))
    val fewest    = conflicts.map(_._2).min
    val best      = conflicts.collect { case (value, n) if n == fewest => value }
    best(random.nextInt(best.size))
  }

  def apply[Var, Value](csp: CSP[Var, Value], maxSteps: Int, random: Random): Option[Map[Var, Value]] = {
    def minConflictsValue(variable: Var, current: Map[Var, Value]): Value =
      MinConflicts.minConflictsValue(csp, variable, current, random)

    @tailrec def loop(current: Map[Var, Value], i: Int): Option[Map[Var, Value]] =
      if (i > maxSteps) None
      else
        csp.variables.filter(v => csp.conflicts(v, current(v), current) > 0) match {
          case Nil => Some(current)
          case conflicted =>
            val variable = conflicted(random.nextInt(conflicted.size))
            loop(current.updated(variable, minConflictsValue(variable, current)), i + 1)
        }

    val initial = csp.variables.foldLeft(Map.empty[Var, Value]) { (current, variable) =>
      current.updated(variable, minConflictsValue(variable, current))
    }
    loop(initial, 1)
  }
}
