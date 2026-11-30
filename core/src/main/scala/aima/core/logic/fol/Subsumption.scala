package aima.core.logic.fol

import aima.core.logic.fol.FOLResolution.FOLClause

/**
  * Subsumption (section 9.5.6 of the 3rd and 4th edition), as the SubsumptionElimination of aima-java: a clause C
  * subsumes a clause D, which is then more specific and can be deleted, if some substitution &theta; of the
  * variables of C makes every literal of C&theta; a literal of D, and C has no more literals than D. For example,
  * P(x) subsumes P(A) and P(A) &or; Q(B). The variables of D are not bound, so they are matched as constants.
  *
  * @author Donato Meoli
  */
object Subsumption {

  /** Whether the clause c subsumes the clause d. */
  def subsumes(c: FOLClause, d: FOLClause): Boolean = {
    def matchAll(literals: List[FOLLiteral], theta: Substitution): Boolean = literals match {
      case Nil => true
      case l :: rest =>
        d.exists(m => matchLiteral(l, m, theta).exists(matchAll(rest, _)))
    }
    c.size <= d.size && matchAll(c, Map.empty)
  }

  /** The substitution, extending theta, that makes the literal l equal to the literal m, if any. */
  def matchLiteral(l: FOLLiteral, m: FOLLiteral, theta: Substitution): Option[Substitution] =
    if (l.positive != m.positive || l.atom.name != m.atom.name || l.atom.args.size != m.atom.args.size) None
    else
      l.atom.args.zip(m.atom.args).foldLeft(Option(theta)) {
        case (acc, (pattern, term)) => acc.flatMap(FOLResolution.matchTerm(pattern, term, _))
      }

  /**
    * Subsumption elimination: the clauses that no other clause subsumes, in their order; of two clauses that subsume
    * each other (equal up to the names of their variables) the first one is kept.
    */
  def apply(clauses: List[FOLClause]): List[FOLClause] =
    clauses.foldLeft(List.empty[FOLClause]) { (kept, d) =>
      if (kept.exists(subsumes(_, d))) kept
      else kept.filterNot(subsumes(d, _)) :+ d
    }
}
