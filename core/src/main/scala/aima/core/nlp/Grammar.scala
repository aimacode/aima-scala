package aima.core.nlp

import aima.core.probability.Distribution

import scala.util.Random

/** A context-free grammar: the rules map a category to its alternative right-hand sides, and the lexicon maps a
  * lexical category to its words.
  *
  * Section 23.1 (3rd edition; 23.2 in the 4th edition), following the Grammar of aima-python.
  *
  * @author Donato Meoli
  */
final case class Grammar(name: String, rules: Map[String, List[List[String]]], lexicon: Map[String, List[String]]) {

  /** The lexical categories of each word. */
  val categories: Map[String, List[String]] =
    lexicon.toList.flatMap { case (category, words) => words.map(word => (word, category)) }.groupMap(_._1)(_._2)

  /** The right-hand sides the category can be rewritten as. */
  def rewritesFor(category: String): List[List[String]] = rules.getOrElse(category, Nil)

  /** Whether the word is of the lexical category. */
  def isa(word: String, category: String): Boolean = categories.getOrElse(word, Nil).contains(category)

  /** The (X, Y, Z) triples of the rules X &rarr; Y Z. */
  def cnfRules: List[(String, String, String)] =
    rules.toList.flatMap { case (x, alternatives) => alternatives.collect { case List(y, z) => (x, y, z) } }

  /** The words of a random derivation of the categories in start: each category with rules is rewritten as one of
    * its right-hand sides, each lexical category as one of its words, chosen uniformly at random; any other token
    * is kept.
    */
  def generateRandom(random: Random, start: String = "S"): String = {
    def rewrite(tokens: List[String]): List[String] = tokens.flatMap { token =>
      rules.get(token) match {
        case Some(alternatives) => rewrite(alternatives(random.nextInt(alternatives.size)))
        case None =>
          lexicon.get(token) match {
            case Some(words) => List(words(random.nextInt(words.size)))
            case None        => List(token)
          }
      }
    }
    rewrite(Grammar.tokenize(start)).mkString(" ")
  }
}

/** The grammars of aima-python, with the readers of rules and lexicons written as text. */
object Grammar {

  /** The tokens of the text separated by blanks. */
  def tokenize(text: String): List[String] = text.trim.split("\\s+").toList.filter(_.nonEmpty)

  /** Rules read from text, as Rules of aima-python: "A" -> "B C | D E" gives A &rarr; B C and A &rarr; D E. */
  def rulesOf(specs: (String, String)*): Map[String, List[List[String]]] =
    specs.map { case (lhs, rhs) => (lhs, rhs.split("\\|").toList.map(tokenize)) }.toMap

  /** A lexicon read from text, as Lexicon of aima-python: "Article" -> "the | a | an". */
  def lexiconOf(specs: (String, String)*): Map[String, List[String]] =
    specs.map { case (lhs, rhs) => (lhs, rhs.split("\\|").toList.map(_.trim)) }.toMap

  /** The grammar E<sub>0</sub> of figures 22.3 and 22.4 (3rd edition; 23.2 and 23.3 in the 4th edition), with the
    * lexicon of aima-python.
    */
  val e0: Grammar = Grammar(
    "E0",
    rulesOf(
      "S"         -> "NP VP | S Conjunction S",
      "NP"        -> "Pronoun | Name | Noun | Article Noun | Digit Digit | NP PP | NP RelClause",
      "VP"        -> "Verb | VP NP | VP Adjective | VP PP | VP Adverb",
      "PP"        -> "Preposition NP",
      "RelClause" -> "That VP"
    ),
    lexiconOf(
      "Noun"        -> "stench | breeze | glitter | nothing | wumpus | pit | pits | gold | east",
      "Verb"        -> "is | see | smell | shoot | fell | stinks | go | grab | carry | kill | turn | feel",
      "Adjective"   -> "right | left | east | south | back | smelly",
      "Adverb"      -> "here | there | nearby | ahead | right | left | east | south | back",
      "Pronoun"     -> "me | you | I | it",
      "Name"        -> "John | Mary | Boston | Aristotle",
      "Article"     -> "the | a | an",
      "Preposition" -> "to | in | on | near",
      "Conjunction" -> "and | or | but",
      "Digit"       -> "0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9",
      "That"        -> "that"
    )
  )

  /** A trivial grammar for testing (E_ in aima-python). */
  val eSimple: Grammar = Grammar(
    "E_",
    rulesOf("S" -> "NP VP", "NP" -> "Art N | Pronoun", "VP" -> "V NP"),
    lexiconOf(
      "Art"     -> "the | a",
      "N"       -> "man | woman | table | shoelace | saw",
      "Pronoun" -> "I | you | it",
      "V"       -> "saw | liked | feel"
    )
  )

  /** A grammar in Chomsky normal form (E_Chomsky in aima-python). */
  val eChomsky: Grammar = Grammar(
    "E_Chomsky",
    rulesOf("S" -> "NP VP", "NP" -> "Article Noun | Adjective Noun", "VP" -> "Verb NP | Verb Adjective"),
    lexiconOf(
      "Article"   -> "the | a | an",
      "Noun"      -> "robot | sheep | fence",
      "Adjective" -> "good | new | sad",
      "Verb"      -> "is | say | are"
    )
  )
}

/** A probabilistic context-free grammar: every rule and every word of the lexicon has a probability.
  *
  * Section 23.1.1 (3rd edition; 23.2.1 in the 4th edition), following the ProbGrammar of aima-python.
  */
final case class ProbGrammar(
    name: String,
    rules: Map[String, List[(List[String], Double)]],
    lexicon: Map[String, List[(String, Double)]]
) {

  /** The lexical categories of each word, with the probability of the word in the category. */
  val categories: Map[String, List[(String, Double)]] =
    lexicon.toList.flatMap {
      case (category, words) => words.map { case (word, p) => (word, (category, p)) }
    }.groupMap(_._1)(_._2)

  def rewritesFor(category: String): List[(List[String], Double)] = rules.getOrElse(category, Nil)

  def isa(word: String, category: String): Boolean = categories.getOrElse(word, Nil).exists(_._1 == category)

  /** The (X, Y, Z, p) tuples of the rules X &rarr; Y Z [p]. */
  def cnfRules: List[(String, String, String, Double)] =
    rules.toList.flatMap { case (x, alternatives) => alternatives.collect { case (List(y, z), p) => (x, y, z, p) } }

  /** The lexicon and the rules X &rarr; Y Z [p] as a grammar for [[CYKParse]]. */
  def toCNF: ProbCNFGrammar =
    ProbCNFGrammar(lexicon.toList.flatMap { case (x, words) => words.map { case (word, p) => (x, word, p) } }, cnfRules)

  /** A random derivation of the categories in start, each rule and word chosen with its probability, and the
    * probability of the derivation: the words joined by blanks, and the product of the probabilities of the rules
    * and words used.
    */
  def generateRandom(random: Random, start: String = "S"): (String, Double) = {
    def rewrite(tokens: List[String]): (List[String], Double) =
      tokens.foldLeft((List.empty[String], 1.0)) {
        case ((words, p), token) =>
          rules.get(token) match {
            case Some(alternatives) =>
              val (rhs, q)      = Distribution.sample(alternatives.map(a => (a, a._2)), random)
              val (derived, r) = rewrite(rhs)
              (words ++ derived, p * q * r)
            case None =>
              lexicon.get(token) match {
                case Some(entries) =>
                  val (word, q) = Distribution.sample(entries.map(e => (e, e._2)), random)
                  (words :+ word, p * q)
                case None => (words :+ token, p)
              }
          }
      }
    val (words, p) = rewrite(Grammar.tokenize(start))
    (words.mkString(" "), p)
  }
}

/** The probabilistic grammars of aima-python, with the readers of rules and lexicons written as text. */
object ProbGrammar {

  /** Rules read from text, as ProbRules of aima-python: "A" -> "B C [0.3] | D E [0.7]". */
  def rulesOf(specs: (String, String)*): Map[String, List[(List[String], Double)]] =
    specs.map {
      case (lhs, rhs) =>
        (lhs, rhs.split("\\|").toList.map(Grammar.tokenize).map(tokens => (tokens.init, probability(tokens.last))))
    }.toMap

  /** A lexicon read from text, as ProbLexicon of aima-python: "Article" -> "the [0.5] | a [0.25] | an [0.25]". */
  def lexiconOf(specs: (String, String)*): Map[String, List[(String, Double)]] =
    specs.map {
      case (lhs, rhs) =>
        (lhs, rhs.split("\\|").toList.map(Grammar.tokenize).map(tokens => (tokens.head, probability(tokens.last))))
    }.toMap

  /** The probability written as [p]. */
  private def probability(token: String): Double = token.stripPrefix("[").stripSuffix("]").toDouble

  /** The probabilistic grammar of the aima-python notebook (E_Prob). */
  val eProb: ProbGrammar = ProbGrammar(
    "E_Prob",
    rulesOf(
      "S" -> "NP VP [0.6] | S Conjunction S [0.4]",
      "NP" -> ("Pronoun [0.2] | Name [0.05] | Noun [0.2] | Article Noun [0.15] | Article Adjs Noun [0.1] " +
        "| Digit [0.05] | NP PP [0.15] | NP RelClause [0.1]"),
      "VP"        -> "Verb [0.3] | VP NP [0.2] | VP Adjective [0.25] | VP PP [0.15] | VP Adverb [0.1]",
      "Adjs"      -> "Adjective [0.5] | Adjective Adjs [0.5]",
      "PP"        -> "Preposition NP [1]",
      "RelClause" -> "RelPro VP [1]"
    ),
    lexiconOf(
      "Verb"        -> "is [0.5] | say [0.3] | are [0.2]",
      "Noun"        -> "robot [0.4] | sheep [0.4] | fence [0.2]",
      "Adjective"   -> "good [0.5] | new [0.2] | sad [0.3]",
      "Adverb"      -> "here [0.6] | lightly [0.1] | now [0.3]",
      "Pronoun"     -> "me [0.3] | you [0.4] | he [0.3]",
      "RelPro"      -> "that [0.5] | who [0.3] | which [0.2]",
      "Name"        -> "john [0.4] | mary [0.4] | peter [0.2]",
      "Article"     -> "the [0.5] | a [0.25] | an [0.25]",
      "Preposition" -> "to [0.4] | in [0.3] | at [0.3]",
      "Conjunction" -> "and [0.5] | or [0.2] | but [0.3]",
      "Digit"       -> "0 [0.35] | 1 [0.35] | 2 [0.3]"
    )
  )

  /** A probabilistic grammar in Chomsky normal form (E_Prob_Chomsky in aima-python). */
  val eProbChomsky: ProbGrammar = ProbGrammar(
    "E_Prob_Chomsky",
    rulesOf(
      "S"  -> "NP VP [1]",
      "NP" -> "Article Noun [0.6] | Adjective Noun [0.4]",
      "VP" -> "Verb NP [0.5] | Verb Adjective [0.5]"
    ),
    lexiconOf(
      "Article"   -> "the [0.5] | a [0.25] | an [0.25]",
      "Noun"      -> "robot [0.4] | sheep [0.4] | fence [0.2]",
      "Adjective" -> "good [0.5] | new [0.2] | sad [0.3]",
      "Verb"      -> "is [0.5] | say [0.3] | are [0.2]"
    )
  )

  /** Another probabilistic grammar in Chomsky normal form (E_Prob_Chomsky_ in aima-python). */
  val eProbChomskyAstronomers: ProbGrammar = ProbGrammar(
    "E_Prob_Chomsky_",
    rulesOf(
      "S"  -> "NP VP [1]",
      "NP" -> "NP PP [0.4] | Noun Verb [0.6]",
      "PP" -> "Preposition NP [1]",
      "VP" -> "Verb NP [0.7] | VP PP [0.3]"
    ),
    lexiconOf(
      "Noun"        -> "astronomers [0.18] | eyes [0.32] | stars [0.32] | telescopes [0.18]",
      "Verb"        -> "saw [0.5] | '' [0.5]",
      "Preposition" -> "with [1]"
    )
  )
}
