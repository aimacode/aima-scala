package aima.core.nlp

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class ChartParseSpec extends Specification {

  def words(sentence: String): List[String] = Grammar.tokenize(sentence)

  "Chart parsing with the grammar E0" should {
    "find one parse of \"the stench is in 2 2\"" in {
      ChartParse.parses(Grammar.e0, words("the stench is in 2 2")) must haveSize(1)
    }
    "find one parse of \"the wumpus is smelly\" and of \"I feel a breeze\"" in {
      (ChartParse.parses(Grammar.e0, words("the wumpus is smelly")) must haveSize(1)) and
        (ChartParse.parses(Grammar.e0, words("I feel a breeze")) must haveSize(1))
    }
    "find no parse of \"the is wumpus\"" in {
      ChartParse.parses(Grammar.e0, words("the is wumpus")) must beEmpty
    }
    "give a tree whose words are those of the sentence" in {
      ChartParse.parses(Grammar.e0, words("the stench is in 2 2")).map(_.tree) must beLike {
        case List(tree @ Phrase("S", _)) => tree.words must beEqualTo(words("the stench is in 2 2"))
      }
    }
    "parse \"I saw it\" as a noun phrase and a verb phrase with the trivial grammar" in {
      ChartParse.parses(Grammar.eSimple, words("I saw it")).map(_.tree) must beEqualTo(
        List(
          Phrase(
            "S",
            List(
              Phrase("NP", List(Phrase("Pronoun", List(Word("I"))))),
              Phrase("VP", List(Phrase("V", List(Word("saw"))), Phrase("NP", List(Phrase("Pronoun", List(Word("it")))))))
            )
          )
        )
      )
    }
  }

  "the edge cases of chart parsing" should {
    "find no parse of the empty sentence and of a word not in the lexicon" in {
      ChartParse.parses(Grammar.e0, Nil) must beEmpty
      ChartParse.parses(Grammar.e0, words("the wumpus is xyzzy")) must beEmpty
    }
  }
}
