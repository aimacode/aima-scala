package aima.core.nlp

import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class GrammarSpec extends Specification {

  "Rules and Lexicon" should {
    "read the alternatives of each category" in {
      Grammar.rulesOf("A" -> "B C | D E", "B" -> "E | a | b c") must beEqualTo(
        Map("A" -> List(List("B", "C"), List("D", "E")), "B" -> List(List("E"), List("a"), List("b", "c")))
      )
    }
    "read the words of each lexical category" in {
      Grammar.lexiconOf("Article" -> "the | a | an", "Pronoun" -> "i | you | he") must beEqualTo(
        Map("Article" -> List("the", "a", "an"), "Pronoun" -> List("i", "you", "he"))
      )
    }
  }

  "A grammar" should {
    val grammar = Grammar(
      "Simplegram",
      Grammar.rulesOf("A" -> "B C | D E", "B" -> "E | a | b c"),
      Grammar.lexiconOf("Article" -> "the | a | an", "Pronoun" -> "i | you | he")
    )

    "give the rewrites of a category and the categories of a word" in {
      (grammar.rewritesFor("A") must beEqualTo(List(List("B", "C"), List("D", "E")))) and
        (grammar.isa("the", "Article") must beTrue) and (grammar.isa("the", "Pronoun") must beFalse)
    }
    "list the binary rules of a grammar in Chomsky normal form" in {
      Grammar.eChomsky.cnfRules must containTheSameElementsAs(
        List(
          ("S", "NP", "VP"),
          ("NP", "Article", "Noun"),
          ("NP", "Adjective", "Noun"),
          ("VP", "Verb", "NP"),
          ("VP", "Verb", "Adjective")
        )
      )
    }
    "generate sentences made of words of the lexicon" in {
      val lexicon = Grammar.lexiconOf("Article" -> "the | a | an", "Pronoun" -> "i | you | he")
      val simple =
        Grammar("Simplegram", Grammar.rulesOf("S" -> "Article | More | Pronoun", "More" -> "Article Pronoun | Pronoun Pronoun"), lexicon)
      val random = new Random(1L)
      val sentences = List.fill(20)(simple.generateRandom(random))
      sentences.forall(s => Grammar.tokenize(s).nonEmpty && Grammar.tokenize(s).forall(t => lexicon.values.exists(_.contains(t)))) must beTrue
    }
  }

  "A probabilistic grammar" should {
    val rules   = ProbGrammar.rulesOf("A" -> "B C [0.3] | D E [0.7]", "B" -> "E [0.1] | a [0.2] | b c [0.7]")
    val lexicon = ProbGrammar.lexiconOf("Article" -> "the [0.5] | a [0.25] | an [0.25]", "Pronoun" -> "i [0.4] | you [0.3] | he [0.3]")

    "read the rules with their probabilities" in {
      rules must beEqualTo(
        Map(
          "A" -> List((List("B", "C"), 0.3), (List("D", "E"), 0.7)),
          "B" -> List((List("E"), 0.1), (List("a"), 0.2), (List("b", "c"), 0.7))
        )
      )
    }
    "read the lexicon with its probabilities" in {
      lexicon must beEqualTo(
        Map(
          "Article" -> List(("the", 0.5), ("a", 0.25), ("an", 0.25)),
          "Pronoun" -> List(("i", 0.4), ("you", 0.3), ("he", 0.3))
        )
      )
    }
    "give the rewrites of a category and the categories of a word" in {
      val grammar = ProbGrammar("Simplegram", rules, lexicon)
      (grammar.rewritesFor("A") must beEqualTo(List((List("B", "C"), 0.3), (List("D", "E"), 0.7)))) and
        (grammar.isa("the", "Article") must beTrue)
    }
    "list the binary rules with their probabilities" in {
      ProbGrammar.eProbChomsky.cnfRules must containTheSameElementsAs(
        List(
          ("S", "NP", "VP", 1.0),
          ("NP", "Article", "Noun", 0.6),
          ("NP", "Adjective", "Noun", 0.4),
          ("VP", "Verb", "NP", 0.5),
          ("VP", "Verb", "Adjective", 0.5)
        )
      )
    }
    "generate sentences with a probability in (0, 1]" in {
      val grammar = ProbGrammar(
        "Simplegram",
        ProbGrammar.rulesOf(
          "S"    -> "Verb [0.5] | More [0.3] | Pronoun [0.1] | nobody is here [0.1]",
          "More" -> "Pronoun Verb [0.7] | Pronoun Pronoun [0.3]"
        ),
        ProbGrammar.lexiconOf("Verb" -> "am [0.5] | are [0.25] | is [0.25]", "Pronoun" -> "i [0.4] | you [0.3] | he [0.3]")
      )
      val random    = new Random(2L)
      val generated = List.fill(20)(grammar.generateRandom(random))
      generated.forall { case (sentence, p) => Grammar.tokenize(sentence).nonEmpty && p > 0.0 && p <= 1.0 } must beTrue
    }
    "give the probability of the derivation of a one-word sentence" in {
      val grammar = ProbGrammar("One", ProbGrammar.rulesOf("S" -> "Verb [1]"), ProbGrammar.lexiconOf("Verb" -> "is [1]"))
      grammar.generateRandom(new Random(3L)) must beEqualTo(("is", 1.0))
    }
  }

  "CYK-PARSE with a probabilistic grammar put in Chomsky normal form" should {
    "parse \"the robot is good\" with probability 0.6 x 0.5 x 0.4 x 0.5 x 0.5 x 0.5" in {
      CYKParse.parse(List("the", "robot", "is", "good"), ProbGrammar.eProbChomsky.toCNF) must beLike {
        case Some((tree, p)) =>
          (tree.words must beEqualTo(List("the", "robot", "is", "good"))) and
            (p must beCloseTo(0.6 * 0.5 * 0.4 * 0.5 * 0.5 * 0.5, 1e-12))
      }
    }
    "find no sentence in \"astronomers saw stars\"" in {
      CYKParse.parse(List("astronomers", "saw", "stars"), ProbGrammar.eProbChomskyAstronomers.toCNF) must beNone
    }
  }
}
