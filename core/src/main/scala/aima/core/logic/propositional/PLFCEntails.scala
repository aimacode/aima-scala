package aima.core.logic.propositional

import scala.annotation.tailrec

/**
  * A propositional definite clause: a conjunction of proposition symbols (the premise) implying a proposition
  * symbol (the conclusion); a fact has an empty premise.
  *
  * @author Donato Meoli
  */
final case class DefiniteClause(premise: List[Symbol], conclusion: Symbol) {
  def toSentence: Sentence = premise match {
    case Nil => conclusion
    case _   => Implies(Sentence.conjunction(premise), conclusion)
  }
}

object DefiniteClause {
  def fact(s: Symbol): DefiniteClause = DefiniteClause(Nil, s)
}

/**
  * <pre>
  * function PL-FC-ENTAILS?(KB, q) returns true or false
  *   inputs: KB, the knowledge base, a set of propositional definite clauses
  *           q, the query, a proposition symbol
  *   count &larr; a table, where count[c] is initially the number of symbols in clause c's premise
  *   inferred &larr; a table, where inferred[s] is initially false for all symbols
  *   queue &larr; a queue of symbols, initially symbols known to be true in KB
  *
  *   while queue is not empty do
  *     p &larr; POP(queue)
  *     if p = q then return true
  *     if inferred[p] = false then
  *       inferred[p] &larr; true
  *       for each clause c in KB where p is in c.PREMISE do
  *         decrement count[c]
  *         if count[c] = 0 then add c.CONCLUSION to queue
  *   return false
  * </pre>
  *
  * Figure 7.15 (3rd and 4th edition): the forward-chaining algorithm for propositional logic.
  *
  * @author Donato Meoli
  */
object PLFCEntails {

  def apply(kb: List[DefiniteClause], q: Symbol): Boolean = {
    val indexed = kb.zipWithIndex
    val count   = indexed.map { case (c, i) => i -> c.premise.distinct.size }.toMap
    val queue   = kb.filter(_.premise.isEmpty).map(_.conclusion)
    forwardChain(indexed, q, count, Set.empty, queue)
  }

  @tailrec private def forwardChain(
      kb: List[(DefiniteClause, Int)],
      q: Symbol,
      count: Map[Int, Int],
      inferred: Set[Symbol],
      queue: List[Symbol]
  ): Boolean = queue match {
    case Nil => false
    case p :: rest =>
      if (p == q) true
      else if (inferred.contains(p)) forwardChain(kb, q, count, inferred, rest)
      else {
        val premiseOfP = kb.collect { case (c, i) if c.premise.contains(p) => i }
        val newCount   = premiseOfP.foldLeft(count)((acc, i) => acc.updated(i, acc(i) - 1))
        val concluded  = kb.collect { case (c, i) if premiseOfP.contains(i) && newCount(i) == 0 => c.conclusion }
        forwardChain(kb, q, newCount, inferred + p, rest ++ concluded)
      }
  }
}
