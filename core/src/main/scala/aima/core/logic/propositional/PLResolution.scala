package aima.core.logic.propositional

import scala.annotation.tailrec

/**
  * <pre>
  * function PL-RESOLUTION(KB, &alpha;) returns true or false
  *   inputs: KB, the knowledge base, a sentence in propositional logic
  *           &alpha;, the query, a sentence in propositional logic
  *
  *   clauses &larr; the set of clauses in the CNF representation of KB &and; &not;&alpha;
  *   new &larr; { }
  *   while true do
  *     for each pair of clauses C<sub>i</sub>, C<sub>j</sub> in clauses do
  *       resolvents &larr; PL-RESOLVE(C<sub>i</sub>, C<sub>j</sub>)
  *       if resolvents contains the empty clause then return true
  *       new &larr; new &cup; resolvents
  *     if new &sube; clauses then return false
  *     clauses &larr; clauses &cup; new
  * </pre>
  *
  * Figure 7.12 (3rd edition; 7.13 in the 4th edition): a simple resolution algorithm for propositional logic.
  * PL-RESOLVE returns the set of all possible clauses obtained by resolving its two inputs; here it leaves out the
  * tautologies, which never help to derive the empty clause.
  *
  * @author Donato Meoli
  */
object PLResolution {

  def apply(kb: Sentence, alpha: Sentence): Boolean = {
    val clauses = CNF(And(kb, Not(alpha))).filterNot(CNF.isTautology)
    // the constant False gives the empty clause before any resolution step
    clauses.contains(Set.empty[Literal]) || resolve(clauses)
  }

  @tailrec private def resolve(clauses: Set[Clause]): Boolean = {
    val indexed = clauses.toVector
    val resolvents = (for {
      i <- indexed.indices
      j <- (i + 1) until indexed.size
      r <- plResolve(indexed(i), indexed(j))
    } yield r).toSet
    if (resolvents.contains(Set.empty[Literal])) true
    else if (resolvents.subsetOf(clauses)) false
    else resolve(clauses ++ resolvents)
  }

  /** The non-tautological clauses obtained by resolving ci and cj on each pair of complementary literals. */
  def plResolve(ci: Clause, cj: Clause): Set[Clause] =
    ci.filter(l => cj.contains(l.negated))
      .map(l => (ci - l) ++ (cj - l.negated))
      .filterNot(CNF.isTautology)
}
