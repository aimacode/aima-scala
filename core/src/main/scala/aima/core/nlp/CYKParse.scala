package aima.core.nlp

/** A probabilistic context-free grammar in Chomsky normal form: lexical rules X &rarr; word [p] and grammar rules
  * X &rarr; Y Z [p].
  *
  * @author Donato Meoli
  */
final case class ProbCNFGrammar(lexical: List[(String, String, Double)], grammar: List[(String, String, String, Double)]) {

  /** The (X, p) pairs of the lexical rules X &rarr; word [p]. */
  def lexicalRules(word: String): List[(String, Double)] = lexical.collect { case (x, `word`, p) => (x, p) }

  /** The (X, Y, Z, p) tuples of the grammar rules X &rarr; Y Z [p]. */
  def grammarRules: List[(String, String, String, Double)] = grammar
}

/**
  * <pre>
  * function CYK-PARSE(words, grammar) returns a table of parse trees
  *   inputs: words, a list of words
  *           grammar, a structure with LEXICALRULES and GRAMMARRULES
  *
  *   T &larr; a table   // T[X, i, k] is most probable X tree spanning words<sub>i:k</sub>
  *   P &larr; a table, initially all 0   // P[X, i, k] is probability of tree T[X, i, k]
  *   // Insert lexical categories for each word.
  *   for i = 1 to LEN(words) do
  *     for each (X, p) in grammar.LEXICALRULES(words<sub>i</sub>) do
  *       P[X, i, i] &larr; p
  *       T[X, i, i] &larr; TREE(X, words<sub>i</sub>)
  *   // Construct X<sub>i:k</sub> from Y<sub>i:j</sub> + Z<sub>j+1:k</sub>, shortest spans first.
  *   for each (i, j, k) in SUBSPANS(LEN(words)) do
  *     for each (X, Y, Z, p) in grammar.GRAMMARRULES do
  *       PYZ &larr; P[Y, i, j] &times; P[Z, j + 1, k] &times; p
  *       if PYZ &gt; P[X, i, k] do
  *         P[X, i, k] &larr; PYZ
  *         T[X, i, k] &larr; TREE(X, T[Y, i, j], T[Z, j + 1, k])
  *   return T
  *
  * function SUBSPANS(N) yields (i, j, k) tuples
  *   for length = 2 to N do
  *     for i = 1 to N + 1 - length do
  *       k &larr; i + length - 1
  *       for j = i to k - 1 do
  *         yield (i, j, k)
  * </pre>
  *
  * Figure 23.5 (3rd edition, where it returns the table P only; 23.5 in the 4th edition).
  *
  * The table maps (X, i, k) to the most probable tree of category X spanning the words i to k, with its
  * probability, which is the table P; the entries with probability 0 are absent. The positions start at 1 as in
  * the book.
  */
object CYKParse {

  type Table = Map[(String, Int, Int), (Tree, Double)]

  def apply(words: List[String], grammar: ProbCNFGrammar): Table = {
    val lexical: Table = words.zipWithIndex.flatMap {
      case (word, index) =>
        grammar.lexicalRules(word).map { case (x, p) => (x, index + 1, index + 1) -> ((Phrase(x, List(Word(word))): Tree, p)) }
    }.toMap

    subspans(words.size).foldLeft(lexical) {
      case (table, (i, j, k)) =>
        grammar.grammarRules.foldLeft(table) {
          case (t, (x, y, z, p)) =>
            (t.get((y, i, j)), t.get((z, j + 1, k))) match {
              case (Some((treeY, pY)), Some((treeZ, pZ))) =>
                val pYZ = pY * pZ * p
                if (pYZ > t.get((x, i, k)).fold(0.0)(_._2)) t.updated((x, i, k), (Phrase(x, List(treeY, treeZ)), pYZ))
                else t
              case _ => t
            }
        }
    }
  }

  /** The (i, j, k) tuples with i &le; j &lt; k covering the spans i to k of N words, by increasing length. */
  def subspans(n: Int): List[(Int, Int, Int)] =
    for {
      length <- (2 to n).toList
      i      <- (1 to n + 1 - length).toList
      k = i + length - 1
      j <- (i until k).toList
    } yield (i, j, k)

  /** The most probable parse of all the words as the given category, with its probability. */
  def parse(words: List[String], grammar: ProbCNFGrammar, start: String = "S"): Option[(Tree, Double)] =
    apply(words, grammar).get((start, 1, words.size))
}
