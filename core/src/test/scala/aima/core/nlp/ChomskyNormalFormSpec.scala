package aima.core.nlp

import org.specs2.mutable.Specification

/**
  * @author Donato Meoli
  */
class ChomskyNormalFormSpec extends Specification {

  private val small = Grammar(
    "G",
    Grammar.rulesOf("S" -> "NP VP", "NP" -> "Name", "VP" -> "Verb | Verb NP"),
    Grammar.lexiconOf("Name" -> "John", "Verb" -> "runs")
  )

  private val longer = Grammar(
    "H",
    Grammar.rulesOf("S" -> "NP VP | S and S", "NP" -> "Name", "VP" -> "Verb NP to NP | Verb"),
    Grammar.lexiconOf("Name" -> "John | Mary", "Verb" -> "gives | runs")
  )

  private val withCategories = Grammar(
    "K",
    Grammar.rulesOf("S" -> "NP VP | S Conj S", "NP" -> "Name", "VP" -> "Verb NP Prep NP | Verb"),
    Grammar.lexiconOf("Name" -> "John | Mary", "Verb" -> "gives | runs", "Prep" -> "to", "Conj" -> "and")
  )

  "the conversion to Chomsky normal form" should {
    "fold the unit rules into the lexicon" in {
      val cnf = ChomskyNormalForm(small)
      cnf.rules("S") must_== List(List("NP", "VP"))
      cnf.lexicon("VP") must_== List("runs")
      cnf.lexicon("NP") must_== List("John")
    }
    "give binary rules only, with the start symbol never on the right" in {
      val cnf = ChomskyNormalForm(longer)
      cnf.rules.values.flatten.forall(_.size == 2) must beTrue
      cnf.rules.values.flatten.exists(_.contains("S")) must beFalse
      // the word inside a rule gets its own symbol
      cnf.lexicon.get("W_to") must beSome(List("to"))
    }
    "accept the same sentences" in {
      val cnf = ChomskyNormalForm(withCategories)
      val sentences = List(
        "John runs",
        "John gives Mary to John",
        "John runs and Mary runs and John gives John to Mary",
        "John gives Mary",
        "runs John",
        "John and Mary runs"
      ).map(Grammar.tokenize)
      sentences.map(s => ChartParse.parses(cnf, s).nonEmpty) must_==
        sentences.map(s => ChartParse.parses(withCategories, s).nonEmpty)
      sentences.map(s => ChartParse.parses(withCategories, s).nonEmpty) must_== List(true, true, true, false, false, false)
    }
    "give a probabilistic grammar binary rules whose probabilities multiply along the unit rules" in {
      val cnf = ChomskyNormalForm.probabilistic(ProbGrammar.eProb)
      val rules = cnf.rules.values.flatten
      // NP -> Pronoun [0.2] and Pronoun -> he [0.3] become NP -> he [0.06]
      (rules.forall(_._1.size == 2) must beTrue) and
        (cnf.lexicon("NP").find(_._1 == "he").map(_._2) must beSome(beCloseTo(0.2 * 0.3, 1e-15)))
    }
    "reject a cycle of unit rules in a probabilistic grammar" in {
      val cyclic = ProbGrammar(
        "C",
        ProbGrammar.rulesOf("S" -> "A B [1]", "A" -> "B [0.5] | a [0.5]", "B" -> "A [0.5] | b [0.5]"),
        Map.empty[String, List[(String, Double)]]
      )
      ChomskyNormalForm.probabilistic(cyclic) must throwA[IllegalArgumentException]
    }
    "make CYK a recognizer with rules of probability 1, also of the words inside the rules" in {
      val recognizer = ChomskyNormalForm.recognizer(ChomskyNormalForm(longer))
      CYKParse.parse(Grammar.tokenize("John gives Mary to John"), recognizer).map(_._2) must beSome(1.0)
      CYKParse.parse(Grammar.tokenize("John gives Mary"), recognizer) must beNone
    }
    "reject an empty right-hand side" in {
      ChomskyNormalForm(Grammar("E", Map("S" -> List(Nil)), Map.empty)) must throwA[IllegalArgumentException]
    }
  }
}
