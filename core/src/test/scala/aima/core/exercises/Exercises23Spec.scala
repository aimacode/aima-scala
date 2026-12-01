package aima.core.exercises

import aima.core.nlp.{CYKParse, ChartParse, Grammar, ProbCNFGrammar}
import org.specs2.mutable.Specification

/**
 * Tests of the exercises of chapter 23 (Natural Language for Communication) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises23Spec extends Specification {

  /** The number of derivations of the words from i (included) to j (excluded) as the category, by dynamic programming. */
  def derivations(grammar: Grammar, words: Vector[String], category: String, i: Int, j: Int): Long = {
    val lexical = if (j == i + 1 && grammar.isa(words(i), category)) 1L else 0L
    lexical + grammar.rewritesFor(category).map(rhs => sequences(grammar, words, rhs, i, j)).sum
  }

  def sequences(grammar: Grammar, words: Vector[String], rhs: List[String], i: Int, j: Int): Long = rhs match {
    case Nil         => if (i == j) 1L else 0L
    case List(last)  => if (j > i) derivations(grammar, words, last, i, j) else 0L
    case first :: rest =>
      (i + 1 until j).map { k =>
        val left = derivations(grammar, words, first, i, k)
        if (left == 0L) 0L else left * sequences(grammar, words, rest, k, j)
      }.sum
  }

  // 23-Natural-Language-For-Communication/ex_7
  "ch23_ex7: grammars B and C generate 'someone walked slowly to the supermarket', A does not" in {
    val lexicon = Grammar.lexiconOf(
      "Pronoun" -> "someone",
      "Verb"    -> "walked",
      "Adv"     -> "slowly",
      "Prep"    -> "to",
      "Article" -> "the",
      "Noun"    -> "supermarket"
    )
    val a = Grammar(
      "A",
      Grammar.rulesOf(
        "S"  -> "NP VP",
        "NP" -> "Pronoun | Article Noun | Noun",
        "VP" -> "VP PP | VP Adv Adv | Verb",
        "PP" -> "Prep NP"
      ),
      lexicon
    )
    val b = Grammar(
      "B",
      Grammar.rulesOf(
        "S"    -> "NP VP",
        "NP"   -> "Pronoun | Noun | Article NP",
        "VP"   -> "Verb Vmod",
        "Vmod" -> "Adv Vmod | Adv",
        "Adv"  -> "PP",
        "PP"   -> "Prep NP"
      ),
      lexicon
    )
    val c = Grammar(
      "C",
      Grammar.rulesOf(
        "S"   -> "NP VP",
        "NP"  -> "Pronoun | Article NP | Noun",
        "VP"  -> "Verb Adv",
        "Adv" -> "Adv Adv | PP",
        "PP"  -> "Prep NP"
      ),
      lexicon
    )
    val sentence = Grammar.tokenize("someone walked slowly to the supermarket")
    val parses   = List(a, b, c).map(g => ChartParse.parses(g, sentence))
    parses.map(_.nonEmpty) must beEqualTo(List(false, true, true))
    parses.flatten.forall(_.tree.words == sentence) must beTrue
  }

  // 23-Natural-Language-For-Communication/ex_11
  "ch23_ex11: the chart parses of 'Sally swims in streams and pools' are all the derivations of the grammar" in {
    val grammar = Grammar(
      "toy",
      Grammar.rulesOf(
        "S"  -> "NP VP",
        "NP" -> "Noun | NP Conj NP | NP PP",
        "VP" -> "Verb | VP Conj VP | VP PP",
        "PP" -> "Prep NP"
      ),
      Grammar.lexiconOf(
        "Noun" -> "Sally | pools | streams | swims",
        "Prep" -> "in",
        "Verb" -> "pools | streams | swims",
        "Conj" -> "and"
      )
    )
    val sentence = Grammar.tokenize("Sally swims in streams and pools")
    val parses   = ChartParse.parses(grammar, sentence)
    parses.forall(_.tree.words == sentence) must beTrue
    parses.map(_.tree).distinct.size.toLong must beEqualTo(derivations(grammar, sentence.toVector, "S", 0, sentence.size))
    parses.size must beGreaterThan(1)
  }

  // 23-Natural-Language-For-Communication/ex_13
  "ch23_ex13: CYK on 'I can fish' returns the more probable of its two parses" in {
    // the PCFG in Chomsky normal form: the unit rules NP -> Noun and NP -> Pronoun folded into the lexicon
    val grammar = ProbCNFGrammar(
      List(
        ("NP", "I", 0.4 * 0.4),
        ("NP", "can", 0.6 * 0.1),
        ("NP", "fish", 0.6 * 0.3),
        ("Verb", "can", 0.01),
        ("Verb", "fish", 0.1),
        ("Modal", "can", 0.3)
      ),
      List(("S", "NP", "VP", 1.0), ("VP", "Verb", "NP", 0.8), ("VP", "Modal", "Verb", 0.2))
    )
    val modalVerb = 1.0 * (0.4 * 0.4) * 0.2 * 0.3 * 0.1
    val verbNoun  = 1.0 * (0.4 * 0.4) * 0.8 * 0.01 * (0.6 * 0.3)
    val parse     = CYKParse.parse(Grammar.tokenize("I can fish"), grammar)
    parse.map(_._2) must beSome(beCloseTo(math.max(modalVerb, verbNoun), 1e-15))
    parse.map(_._1.words) must beSome(List("I", "can", "fish"))
    modalVerb must beGreaterThan(verbNoun)
  }
}
