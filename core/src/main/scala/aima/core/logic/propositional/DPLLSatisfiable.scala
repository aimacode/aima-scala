package aima.core.logic.propositional

/**
  * <pre>
  * function DPLL-SATISFIABLE?(s) returns true or false
  *   inputs: s, a sentence in propositional logic
  *
  *   clauses &larr; the set of clauses in the CNF representation of s
  *   symbols &larr; a list of the proposition symbols in s
  *   return DPLL(clauses, symbols, { })
  *
  * function DPLL(clauses, symbols, model) returns true or false
  *
  *   if every clause in clauses is true in model then return true
  *   if some clause in clauses is false in model then return false
  *   P, value &larr; FIND-PURE-SYMBOL(symbols, clauses, model)
  *   if P is non-null then return DPLL(clauses, symbols - P, model &cup; {P=value})
  *   P, value &larr; FIND-UNIT-CLAUSE(clauses, model)
  *   if P is non-null then return DPLL(clauses, symbols - P, model &cup; {P=value})
  *   P &larr; FIRST(symbols); rest &larr; REST(symbols)
  *   return DPLL(clauses, rest, model &cup; {P=true}) or
  *          DPLL(clauses, rest, model &cup; {P=false})
  * </pre>
  *
  * Figure 7.17 (3rd and 4th edition): the DPLL algorithm for checking satisfiability of a sentence in propositional
  * logic. Here DPLL returns the (partial) model it found rather than true, so that it can serve as the SAT solver of
  * SATPLAN and of the entailment test of a knowledge base.
  *
  * The clauses are kept simplified by the model: a clause true in the model is dropped and the false literals are
  * removed from the others, so that "every clause is true" means that no clause is left and "some clause is false"
  * that the empty clause is left. A symbol that occurs in no clause left can take any value, so DPLL branches on one
  * of the symbols that still occur: the first one, or the one chosen by a branching heuristic (see
  * [[BranchingHeuristics]]), which also chooses the value to try first.
  *
  * @author Donato Meoli
  */
object DPLLSatisfiable {
  import BranchingHeuristics.{BranchingHeuristic, noBranchingHeuristic}

  def apply(s: Sentence): Boolean = satisfyingModel(s).isDefined

  /** A model that satisfies the sentence, if any. */
  def satisfyingModel(s: Sentence): Option[Model] = dpll(CNF(s), s.symbols, Map.empty)

  /** A model that satisfies the sentence, if any, branching with the heuristic. */
  def satisfyingModel(s: Sentence, heuristic: BranchingHeuristic): Option[Model] =
    dpll(CNF(s), s.symbols, Map.empty, heuristic)

  /** A model that satisfies a set of clauses, if any. */
  def solve(clauses: Set[Clause]): Option[Model] = dpll(clauses, CNF.symbols(clauses), Map.empty)

  /** True if kb entails alpha, i.e., if kb &and; &not;alpha is unsatisfiable. */
  def entails(kb: Sentence, alpha: Sentence): Boolean = !apply(And(kb, Not(alpha)))

  def dpll(clauses: Set[Clause], symbols: List[Symbol], model: Model): Option[Model] =
    dpll(clauses, symbols, model, noBranchingHeuristic)

  /** DPLL with a branching heuristic, which chooses the symbol to branch on and the value to try first. */
  def dpll(clauses: Set[Clause], symbols: List[Symbol], model: Model, heuristic: BranchingHeuristic): Option[Model] = {
    val open = clauses
      .filterNot(clauseValue(_, model).contains(true))
      .map(_.filterNot(_.value(model).contains(false)))
    search(open, symbols.filterNot(model.contains), model, heuristic)
  }

  private def search(
      clauses: Set[Clause],
      symbols: List[Symbol],
      model: Model,
      heuristic: BranchingHeuristic
  ): Option[Model] =
    if (clauses.isEmpty) Some(model)
    else if (clauses.contains(Set.empty[Literal])) None
    else
      findPureSymbol(symbols, clauses).orElse(findUnitClause(clauses)) match {
        case Some((p, value)) =>
          search(assign(clauses, p, value), symbols.filterNot(_ == p), model + (p -> value), heuristic)
        case None =>
          val occurring  = clauses.flatten.map(_.symbol)
          val candidates = symbols.filter(occurring)
          val (p, value) = heuristic(if (candidates.isEmpty) occurring.toList else candidates, clauses)
          val rest       = symbols.filterNot(_ == p)
          search(assign(clauses, p, value), rest, model + (p -> value), heuristic)
            .orElse(search(assign(clauses, p, !value), rest, model + (p -> !value), heuristic))
      }

  /** The clauses simplified by the assignment of value to p. */
  def assign(clauses: Set[Clause], p: Symbol, value: Boolean): Set[Clause] =
    clauses.collect { case c if !c.contains(Literal(p, value)) => c - Literal(p, !value) }

  /** The value of a clause in a partial model: true if some literal is true, false if all are false. */
  def clauseValue(c: Clause, model: Model): Option[Boolean] = {
    val values = c.toList.map(_.value(model))
    if (values.contains(Some(true))) Some(true)
    else if (values.forall(_.isDefined)) Some(false)
    else None
  }

  /**
    * FIND-PURE-SYMBOL: a symbol that appears with the same sign in every clause (not yet true in the model) where it
    * appears, with the value that makes its literals true.
    */
  def findPureSymbol(symbols: List[Symbol], clauses: Set[Clause]): Option[(Symbol, Boolean)] = {
    val literals = clauses.flatten
    symbols.iterator.flatMap { p =>
      val positive = literals.contains(Literal(p, positive = true))
      val negative = literals.contains(Literal(p, positive = false))
      if (positive && !negative) Some(p -> true)
      else if (negative && !positive) Some(p -> false)
      else None
    }.nextOption()
  }

  /**
    * FIND-UNIT-CLAUSE: a clause whose literals, but one, are all false in the model (so that it is left with one
    * literal), with the symbol of that literal and the value that makes it true.
    */
  def findUnitClause(clauses: Set[Clause]): Option[(Symbol, Boolean)] =
    clauses.find(_.size == 1).flatMap(_.headOption).map(l => l.symbol -> l.positive)
}
