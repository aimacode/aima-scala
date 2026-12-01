package aima.core.nlp

/** The probabilistic grammar E<sub>0</sub> of the wumpus world, with its lexicon, put in Chomsky normal form for
  * [[CYKParse]].
  *
  * Figures 22.3 and 22.4 (3rd edition; 23.2 and 23.3 in the 4th edition).
  *
  * The lexicon keeps the words listed in the book for each category, with their probabilities (the book's "..."
  * stands for the rest of the probability mass, which is left out). The rules of E<sub>0</sub> become rules in
  * Chomsky normal form as follows: a rule with one category on the right, such as NP &rarr; Pronoun [0.30], is
  * folded into lexical rules NP &rarr; word [0.30 &times; p] for each Pronoun &rarr; word [p]; a rule with three
  * categories on the right is split in two with a new category, as S &rarr; S ConjS [0.10] with ConjS &rarr; Conj S
  * [1.00], and NP &rarr; ArticleAdjs Noun [0.05] with ArticleAdjs &rarr; Article Adjs [1.00]. A word whose lexical
  * category is folded in this way gets a tree of a single phrase above it, such as [NP it] for [NP [Pronoun it]].
  *
  * @author Donato Meoli
  */
object E0 {

  val lexicon: Map[String, List[(String, Double)]] = Map(
    "Noun"      -> List("stench" -> 0.05, "breeze" -> 0.10, "wumpus" -> 0.15, "pits" -> 0.05),
    "Verb"      -> List("is" -> 0.10, "feel" -> 0.10, "smells" -> 0.10, "stinks" -> 0.05),
    "Adjective" -> List("right" -> 0.10, "dead" -> 0.05, "smelly" -> 0.02, "breezy" -> 0.02),
    "Adverb"    -> List("here" -> 0.05, "ahead" -> 0.05, "nearby" -> 0.02),
    "Pronoun"   -> List("me" -> 0.10, "you" -> 0.03, "I" -> 0.10, "it" -> 0.10),
    "RelPro"    -> List("that" -> 0.40, "which" -> 0.15, "who" -> 0.20, "whom" -> 0.02),
    "Name"      -> List("John" -> 0.01, "Mary" -> 0.01, "Boston" -> 0.01),
    "Article"   -> List("the" -> 0.40, "a" -> 0.30, "an" -> 0.10, "every" -> 0.05),
    "Prep"      -> List("to" -> 0.20, "in" -> 0.10, "on" -> 0.05, "near" -> 0.10),
    "Conj"      -> List("and" -> 0.50, "or" -> 0.10, "but" -> 0.20, "yet" -> 0.02),
    "Digit"     -> List("0" -> 0.20, "1" -> 0.20, "2" -> 0.20, "3" -> 0.20, "4" -> 0.20)
  )

  /** The rules X &rarr; Y [p] of E<sub>0</sub> with a single lexical category on the right. */
  val unitRules: List[(String, String, Double)] = List(
    ("NP", "Pronoun", 0.30),
    ("NP", "Name", 0.10),
    ("NP", "Noun", 0.10),
    ("VP", "Verb", 0.40),
    ("Adjs", "Adjective", 0.80)
  )

  val grammarRules: List[(String, String, String, Double)] = List(
    ("S", "NP", "VP", 0.90),
    ("S", "S", "ConjS", 0.10),
    ("ConjS", "Conj", "S", 1.00),
    ("NP", "Article", "Noun", 0.25),
    ("NP", "ArticleAdjs", "Noun", 0.05),
    ("ArticleAdjs", "Article", "Adjs", 1.00),
    ("NP", "Digit", "Digit", 0.05),
    ("NP", "NP", "PP", 0.10),
    ("NP", "NP", "RelClause", 0.05),
    ("VP", "VP", "NP", 0.35),
    ("VP", "VP", "Adjective", 0.05),
    ("VP", "VP", "PP", 0.10),
    ("VP", "VP", "Adverb", 0.10),
    ("Adjs", "Adjective", "Adjs", 0.20),
    ("PP", "Prep", "NP", 1.00),
    ("RelClause", "RelPro", "VP", 1.00)
  )

  val grammar: ProbCNFGrammar = {
    val lexical = lexicon.toList.flatMap { case (category, words) => words.map { case (w, p) => (category, w, p) } }
    val folded = for {
      (x, y, q) <- unitRules
      (w, p)    <- lexicon.getOrElse(y, Nil)
    } yield (x, w, q * p)
    ProbCNFGrammar(lexical ++ folded, grammarRules)
  }
}
