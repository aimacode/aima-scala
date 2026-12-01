package aima.core.logic.fol

import scala.annotation.tailrec

/**
  * <pre>
  * function FOL-FC-ASK(KB, &alpha;) returns a substitution or false
  *   inputs: KB, the knowledge base, a set of first-order definite clauses
  *           &alpha;, the query, an atomic sentence
  *
  *   while true do
  *     new &larr; { } // The set of new sentences inferred on each iteration
  *     for each rule in KB do
  *       (p<sub>1</sub> &and; ... &and; p<sub>n</sub> &rArr; q) &larr; STANDARDIZE-VARIABLES(rule)
  *       for each &theta; such that SUBST(&theta;, p<sub>1</sub> &and; ... &and; p<sub>n</sub>) = SUBST(&theta;, p'<sub>1</sub> &and; ... &and; p'<sub>n</sub>)
  *                    for some p'<sub>1</sub>, ..., p'<sub>n</sub> in KB
  *         q' &larr; SUBST(&theta;, q)
  *         if q' does not unify with some sentence already in KB or new then
  *           add q' to new
  *           &phi; &larr; UNIFY(q', &alpha;)
  *           if &phi; is not failure then return &phi;
  *     if new = { } then return false
  *     add new to KB
  * </pre>
  *
  * Figure 9.3 (3rd and 4th edition): a conceptually straightforward, but inefficient, forward-chaining algorithm.
  * The premises are matched against the facts (the clauses without premises) of the KB; false is None.
  *
  * @author Donato Meoli
  */
object FOLFCAsk {

  /** A fact of the KB answers the query at once; otherwise the facts it entails are inferred until one does. */
  def apply(kb: List[DefiniteClause], alpha: Predicate): Option[Substitution] =
    kb.iterator.filter(_.premises.isEmpty).map(c => Unify(c.conclusion, alpha)).collectFirst { case Some(phi) => phi } match {
      case known @ Some(_) => known
      case None            => forwardChain(kb, alpha, 0)
    }

  @tailrec private def forwardChain(kb: List[DefiniteClause], alpha: Predicate, iteration: Int): Option[Substitution] = {
    val facts = kb.filter(_.premises.isEmpty).map(_.conclusion)
    val inferred = for {
      (rule, i) <- kb.zipWithIndex.filter(_._1.premises.nonEmpty)
      standardized = rule.standardize(s"$iteration.$i")
      theta <- matches(standardized.premises, facts, Map.empty)
    } yield Subst.atom(theta, standardized.conclusion)
    addNew(inferred, facts, Nil, alpha) match {
      case Left(phi)  => Some(phi)
      case Right(Nil) => None
      case Right(newFacts) =>
        forwardChain(kb ++ newFacts.map(DefiniteClause.fact), alpha, iteration + 1)
    }
  }

  /** The substitutions that make the premises identical to some facts, extending theta. */
  def matches(premises: List[Predicate], facts: List[Predicate], theta: Substitution): List[Substitution] =
    premises match {
      case Nil => List(theta)
      case p :: rest =>
        val first = Subst.atom(theta, p)
        facts.flatMap(f => Unify.atoms(first, f, Some(theta)).toList).flatMap(matches(rest, facts, _))
    }

  /** Adds to new the inferred sentences that do not unify with a known one, until one of them unifies with alpha. */
  @tailrec private def addNew(
      inferred: List[Predicate],
      facts: List[Predicate],
      added: List[Predicate],
      alpha: Predicate
  ): Either[Substitution, List[Predicate]] = inferred match {
    case Nil => Right(added.reverse)
    case q :: rest =>
      if ((facts ++ added).exists(f => Unify(q, f).isDefined)) addNew(rest, facts, added, alpha)
      else
        Unify(q, alpha) match {
          case Some(phi) => Left(phi)
          case None      => addNew(rest, facts, q :: added, alpha)
        }
  }
}
