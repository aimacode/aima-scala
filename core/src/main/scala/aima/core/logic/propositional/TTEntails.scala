package aima.core.logic.propositional

/**
  * <pre>
  * function TT-ENTAILS?(KB, &alpha;) returns true or false
  *   inputs: KB, the knowledge base, a sentence in propositional logic
  *           &alpha;, the query, a sentence in propositional logic
  *
  *   symbols &larr; a list of the proposition symbols in KB and &alpha;
  *   return TT-CHECK-ALL(KB, &alpha;, symbols, { })
  *
  * function TT-CHECK-ALL(KB, &alpha;, symbols, model) returns true or false
  *   if EMPTY?(symbols) then
  *     if PL-TRUE?(KB, model) then return PL-TRUE?(&alpha;, model)
  *     else return true // when KB is false, always return true
  *   else
  *     P &larr; FIRST(symbols)
  *     rest &larr; REST(symbols)
  *     return (TT-CHECK-ALL(KB, &alpha;, rest, model &cup; {P = true})
  *             and
  *             TT-CHECK-ALL(KB, &alpha;, rest, model &cup; {P = false}))
  * </pre>
  *
  * Figure 7.10 (3rd and 4th edition): a truth-table enumeration algorithm for deciding propositional entailment.
  *
  * @author Donato Meoli
  */
object TTEntails {

  def apply(kb: Sentence, alpha: Sentence): Boolean =
    ttCheckAll(kb, alpha, (kb.symbols ++ alpha.symbols).distinct, Map.empty)

  def ttCheckAll(kb: Sentence, alpha: Sentence, symbols: List[Symbol], model: Model): Boolean = symbols match {
    case Nil =>
      if (Sentence.plTrue(kb, model).contains(true)) Sentence.plTrue(alpha, model).contains(true)
      else true
    case p :: rest =>
      ttCheckAll(kb, alpha, rest, model + (p -> true)) && ttCheckAll(kb, alpha, rest, model + (p -> false))
  }
}
