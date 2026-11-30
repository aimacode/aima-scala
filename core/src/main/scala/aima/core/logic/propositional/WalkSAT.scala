package aima.core.logic.propositional

import scala.annotation.tailrec
import scala.util.Random

/**
  * <pre>
  * function WALKSAT(clauses, p, max_flips) returns a satisfying model or failure
  *   inputs: clauses, a set of clauses in propositional logic
  *           p, the probability of choosing to do a "random walk" move, typically around 0.5
  *           max_flips, number of value flips allowed before giving up
  *
  *   model &larr; a random assignment of true/false to the symbols in clauses
  *   for each i = 1 to max_flips do
  *     if model satisfies clauses then return model
  *     clause &larr; a randomly selected clause from clauses that is false in model
  *     if RANDOM(0, 1) &le; p then
  *       flip the value in model of a randomly selected symbol from clause
  *     else flip whichever symbol in clause maximizes the number of satisfied clauses
  *   return failure
  * </pre>
  *
  * Figure 7.18 (3rd and 4th edition): the WALKSAT algorithm for checking satisfiability by randomly flipping the
  * values of variables. The random generator is a parameter, so that a seeded one makes a run reproducible.
  *
  * @author Donato Meoli
  */
object WalkSAT {

  def apply(clauses: Set[Clause], p: Double, maxFlips: Int, random: Random): Option[Model] = {
    val clauseList = clauses.toList
    val model      = CNF.symbols(clauses).map(s => s -> random.nextBoolean()).toMap
    walk(clauseList, p, maxFlips, random, model, 1)
  }

  @tailrec private def walk(
      clauses: List[Clause],
      p: Double,
      maxFlips: Int,
      random: Random,
      model: Model,
      i: Int
  ): Option[Model] =
    if (i > maxFlips) None
    else
      clauses.filterNot(satisfies(_, model)) match {
        case Nil => Some(model)
        case falseClauses =>
          val clause = falseClauses(random.nextInt(falseClauses.size)).toList.map(_.symbol)
          if (clause.isEmpty) None // the empty clause is false in every model
          else {
            val symbol =
              if (random.nextDouble() <= p) clause(random.nextInt(clause.size))
              else clause.maxBy(s => satisfiedCount(clauses, flip(model, s)))
            walk(clauses, p, maxFlips, random, flip(model, symbol), i + 1)
          }
      }

  private def satisfies(c: Clause, model: Model): Boolean = c.exists(_.value(model).contains(true))

  private def satisfiedCount(clauses: List[Clause], model: Model): Int = clauses.count(satisfies(_, model))

  private def flip(model: Model, s: Symbol): Model = model.updated(s, !model(s))
}
