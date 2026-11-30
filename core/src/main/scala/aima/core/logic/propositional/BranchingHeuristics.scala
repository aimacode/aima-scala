package aima.core.logic.propositional

import scala.math.Ordering.Double.TotalOrdering

/**
  * The branching heuristics of DPLL (section 7.6.1, "variable and value ordering"), as in aima-python's logic.py: a
  * heuristic chooses, among the candidate symbols, the one to branch on and the value to try first, given the clauses
  * whose value is still unknown (simplified by the model, so their false literals are gone). Every heuristic breaks
  * ties in favor of the first candidate.
  *
  * The heuristics come from the literature on DPLL solvers: MOMS (maximum occurrences in clauses of minimum size) and
  * its two-sided variant of Freeman, Improvements to propositional satisfiability search algorithms (PhD thesis,
  * 1995), with POSIT and the variant of Zabih and McAllester (A rearrangement search strategy for determining
  * propositional satisfiability, AAAI 1988); DLIS and DLCS (dynamic largest individual or combined sum) of
  * Marques-Silva, The impact of branching heuristics in propositional satisfiability algorithms (EPIA 1999); and
  * the one- and two-sided rules of Jeroslow and Wang, Solving propositional satisfiability problems (Annals of
  * Mathematics and Artificial Intelligence, 1990).
  *
  * @author Donato Meoli
  */
object BranchingHeuristics {

  /** A heuristic: the symbol to branch on, among the non-empty list of candidates, and the value to try first. */
  type BranchingHeuristic = (List[Symbol], Set[Clause]) => (Symbol, Boolean)

  /** The first candidate, tried with true. */
  val noBranchingHeuristic: BranchingHeuristic = (symbols, _) => (symbols.head, true)

  /** MOMS: the symbol with the most occurrences in the clauses of minimum size, tried with true. */
  val moms: BranchingHeuristic = (symbols, clauses) => {
    val scores = symbolCounts(minClauses(clauses))
    (symbols.maxBy(score(scores, _)), true)
  }

  /** MOMS with the score (f(x) + f(&not;x)) 2<sup>k</sup> + f(x) f(&not;x) of Freeman, where f counts the
    * occurrences of a literal in the clauses of minimum size; the value makes the more frequent literal true.
    */
  def momsf(k: Int): BranchingHeuristic = (symbols, clauses) => {
    val f = literalCounts(minClauses(clauses))
    oneSided(symbols, f, p => (pos(f, p) + neg(f, p)) * math.pow(2, k.toDouble) + pos(f, p) * neg(f, p))
  }

  /** POSIT: the symbol with the most occurrences, of either sign, in the clauses of minimum size. */
  val posit: BranchingHeuristic = (symbols, clauses) => {
    val f = literalCounts(minClauses(clauses))
    oneSided(symbols, f, p => pos(f, p) + neg(f, p))
  }

  /** The MOMS of Zabih and McAllester: the most negative occurrences in the clauses of minimum size, with true. */
  val zm: BranchingHeuristic = (symbols, clauses) => {
    val f = literalCounts(minClauses(clauses))
    (symbols.maxBy(neg(f, _)), true)
  }

  /** DLIS: the symbol whose positive literal occurs in the most clauses. */
  val dlis: BranchingHeuristic = (symbols, clauses) => {
    val f = literalCounts(clauses)
    oneSided(symbols, f, pos(f, _))
  }

  /** DLCS: the symbol with the most occurrences, of either sign, in the clauses. */
  val dlcs: BranchingHeuristic = (symbols, clauses) => {
    val f = literalCounts(clauses)
    oneSided(symbols, f, p => pos(f, p) + neg(f, p))
  }

  /** Jeroslow-Wang: the symbol maximizing J(x), the sum of 2<sup>-|c|</sup> over the clauses c where x occurs, tried
    * with true.
    */
  val jw: BranchingHeuristic = (symbols, clauses) => {
    val j = clauses.toList.flatMap(c => c.toList.map(_.symbol).distinct.map(_ -> math.pow(2, -c.size.toDouble)))
    val scores = j.groupMapReduce(_._1)(_._2)(_ + _)
    (symbols.maxBy(scores.getOrElse(_, 0.0)), true)
  }

  /** The two-sided Jeroslow-Wang rule: the symbol maximizing J(x) + J(&not;x), with J counted per literal. */
  val jw2: BranchingHeuristic = (symbols, clauses) => {
    val j = clauses.toList.flatMap(c => c.toList.map(_ -> math.pow(2, -c.size.toDouble)))
    val scores = j.groupMapReduce(_._1)(_._2)(_ + _)
    oneSided(symbols, scores, p => pos(scores, p) + neg(scores, p))
  }

  /** The heuristics by name, as in aima-python. */
  val all: List[(String, BranchingHeuristic)] = List(
    "no_branching_heuristic" -> noBranchingHeuristic,
    "moms"                   -> moms,
    "momsf"                  -> momsf(0),
    "posit"                  -> posit,
    "zm"                     -> zm,
    "dlis"                   -> dlis,
    "dlcs"                   -> dlcs,
    "jw"                     -> jw,
    "jw2"                    -> jw2
  )

  /** The clauses of minimum size, unit clauses aside (DPLL propagates them before branching). */
  def minClauses(clauses: Set[Clause]): Set[Clause] =
    clauses.toList.map(_.size).minOption match {
      case None       => Set.empty[Clause]
      case Some(size) => clauses.filter(_.size == math.max(size, 2))
    }

  private def symbolCounts(clauses: Set[Clause]): Map[Symbol, Double] =
    clauses.toList.flatMap(_.toList.map(_.symbol).distinct).groupMapReduce(identity)(_ => 1.0)(_ + _)

  private def literalCounts(clauses: Set[Clause]): Map[Literal, Double] =
    clauses.toList.flatMap(_.toList).groupMapReduce(identity)(_ => 1.0)(_ + _)

  private def score(scores: Map[Symbol, Double], p: Symbol): Double = scores.getOrElse(p, 0.0)

  private def pos(f: Map[Literal, Double], p: Symbol): Double = f.getOrElse(Literal(p, positive = true), 0.0)

  private def neg(f: Map[Literal, Double], p: Symbol): Double = f.getOrElse(Literal(p, positive = false), 0.0)

  /** The symbol maximizing the score, with the value that makes its more frequent literal true. */
  private def oneSided(
      symbols: List[Symbol],
      f: Map[Literal, Double],
      by: Symbol => Double
  ): (Symbol, Boolean) = {
    val p = symbols.maxBy(by)
    (p, pos(f, p) >= neg(f, p))
  }
}
