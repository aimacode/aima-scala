package aima.core.nlp

/** The inside algorithm (section 23.3 of the 4th edition): the probability P(words) that a probabilistic grammar
  * assigns to a sentence, summed over all its parse trees with the start symbol as root. It is the dynamic program of
  * [[CYKParse]] with a sum in place of the max, so that P[X, i, k] is the probability that X derives the words i to
  * k (from 1, as in the book).
  *
  * A [[ProbGrammar]] that is not in Chomsky normal form is first converted by [[ChomskyNormalForm.probabilistic]],
  * which keeps the probability of every sentence.
  *
  * @author Donato Meoli
  */
object InsideAlgorithm {

  type Table = Map[(String, Int, Int), Double]

  def apply(words: List[String], grammar: ProbCNFGrammar, start: String): Double =
    table(words, grammar).getOrElse((start, 1, words.size), 0.0)

  def apply(words: List[String], grammar: ProbGrammar, start: String = "S"): Double = {
    val symbols = grammar.rules.keySet ++ grammar.lexicon.keySet
    val inCNF = grammar.rules.values.flatten.forall { case (rhs, _) => rhs.size == 2 && rhs.forall(symbols) }
    apply(words, (if (inCNF) grammar else ChomskyNormalForm.probabilistic(grammar, start)).toCNF, start)
  }

  /** The inside probabilities P[X, i, k] of the spans of the words, the entries with probability 0 being absent. */
  def table(words: List[String], grammar: ProbCNFGrammar): Table = {
    val lexical = words.zipWithIndex
      .flatMap { case (word, index) => grammar.lexicalRules(word).map { case (x, p) => ((x, index + 1, index + 1), p) } }
      .groupMapReduce(_._1)(_._2)(_ + _)

    CYKParse.subspans(words.size).foldLeft(lexical) {
      case (inside, (i, j, k)) =>
        grammar.grammarRules.foldLeft(inside) {
          case (t, (x, y, z, p)) =>
            (t.get((y, i, j)), t.get((z, j + 1, k))) match {
              case (Some(pY), Some(pZ)) => t.updated((x, i, k), t.getOrElse((x, i, k), 0.0) + pY * pZ * p)
              case _                    => t
            }
        }
    }
  }
}
