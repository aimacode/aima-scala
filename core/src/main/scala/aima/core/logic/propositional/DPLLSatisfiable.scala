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
  * @author Donato Meoli
  */
object DPLLSatisfiable {

  def apply(s: Sentence): Boolean = satisfyingModel(s).isDefined

  /** A model that satisfies the sentence, if any. */
  def satisfyingModel(s: Sentence): Option[Model] = dpll(CNF(s), s.symbols, Map.empty)

  /** A model that satisfies a set of clauses, if any. */
  def solve(clauses: Set[Clause]): Option[Model] = dpll(clauses, CNF.symbols(clauses), Map.empty)

  /** True if kb entails alpha, i.e., if kb &and; &not;alpha is unsatisfiable. */
  def entails(kb: Sentence, alpha: Sentence): Boolean = !apply(And(kb, Not(alpha)))

  def dpll(clauses: Set[Clause], symbols: List[Symbol], model: Model): Option[Model] = {
    val values = clauses.toList.map(clauseValue(_, model))
    if (values.forall(_.contains(true))) Some(model)
    else if (values.exists(_.contains(false))) None
    else
      findPureSymbol(symbols, clauses, model) match {
        case Some((p, value)) => dpll(clauses, symbols.filterNot(_ == p), model + (p -> value))
        case None =>
          findUnitClause(clauses, model) match {
            case Some((p, value)) => dpll(clauses, symbols.filterNot(_ == p), model + (p -> value))
            case None =>
              symbols match {
                case p :: rest =>
                  dpll(clauses, rest, model + (p -> true)).orElse(dpll(clauses, rest, model + (p -> false)))
                case Nil => None // only when some symbol of the clauses is missing from symbols
              }
          }
      }
  }

  /** The value of a clause in a partial model: true if some literal is true, false if all are false. */
  def clauseValue(c: Clause, model: Model): Option[Boolean] = {
    val values = c.toList.map(_.value(model))
    if (values.contains(Some(true))) Some(true)
    else if (values.forall(_.isDefined)) Some(false)
    else None
  }

  /**
    * A symbol that appears with the same sign in every clause not yet true in the model, with the value that makes
    * its literals true.
    */
  def findPureSymbol(symbols: List[Symbol], clauses: Set[Clause], model: Model): Option[(Symbol, Boolean)] = {
    val literals = clauses.filterNot(clauseValue(_, model).contains(true)).flatten
    symbols.iterator.flatMap { p =>
      val positive = literals.contains(Literal(p, positive = true))
      val negative = literals.contains(Literal(p, positive = false))
      if (positive && !negative) Some(p -> true)
      else if (negative && !positive) Some(p -> false)
      else None
    }.nextOption()
  }

  /**
    * A clause not yet true in the model whose literals are all false but one, unassigned: the symbol of that literal
    * with the value that makes it true.
    */
  def findUnitClause(clauses: Set[Clause], model: Model): Option[(Symbol, Boolean)] =
    clauses.iterator.flatMap { c =>
      if (clauseValue(c, model).contains(true)) None
      else
        c.toList.filterNot(l => model.contains(l.symbol)) match {
          case l :: Nil => Some(l.symbol -> l.positive)
          case _        => None
        }
    }.nextOption()
}
