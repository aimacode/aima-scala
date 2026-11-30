package aima.core.logic.propositional

/**
  * A propositional knowledge base: TELL adds a sentence, kept also in CNF, and ASK decides entailment with DPLL
  * (the KB entails &alpha; if and only if KB &and; &not;&alpha; is unsatisfiable).
  *
  * @author Donato Meoli
  */
final class PropKB private (val sentences: List[Sentence], val clauses: Set[Clause]) {

  def tell(s: Sentence): PropKB = new PropKB(sentences :+ s, clauses ++ CNF(s))

  def ask(alpha: Sentence): Boolean = {
    val query = clauses ++ CNF(Not(alpha))
    DPLLSatisfiable.dpll(query, CNF.symbols(query), Map.empty).isEmpty
  }
}

object PropKB {
  val empty: PropKB = new PropKB(Nil, Set.empty)

  def apply(sentences: Sentence*): PropKB = sentences.foldLeft(empty)(_ tell _)
}
