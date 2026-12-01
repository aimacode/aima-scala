package aima.core.nlp

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class ParsingAsSearchSpec extends Specification {

  def words(sentence: String): List[String] = Grammar.tokenize(sentence)

  "The successors of a state" should {
    "first rewrite the words into their lexical categories" in {
      ParsingAsSearch.successors(Grammar.e0, List("the", "wumpus")) must_==
        List(List("Article", "wumpus"), List("the", "Noun"))
    }
    "then reduce the spans that are the right-hand side of a rule" in {
      ParsingAsSearch.successors(Grammar.e0, List("Article", "Noun")).toSet must_==
        Set(List("NP"), List("Article", "NP"))
    }
  }

  "A* search parsing with the grammar E0" should {
    "reduce \"the wumpus is smelly\", \"I feel a breeze\" and \"the stench is in 2 2\" to S" in {
      List("the wumpus is smelly", "I feel a breeze", "the stench is in 2 2").map { sentence =>
        ParsingAsSearch.astarSearchParsing(words(sentence), Grammar.e0)
      } must_== List(true, true, true)
    }
    "fail on \"the is wupus smelly\" and \"is the wumpus\"" in {
      (ParsingAsSearch.astarSearchParsing(words("the is wupus smelly"), Grammar.e0) must beFalse) and
        (ParsingAsSearch.astarSearchParsing(words("is the wumpus"), Grammar.e0) must beFalse)
    }
  }

  "Beam search parsing with the grammar E0 and a beam of 3" should {
    "reduce \"the wumpus is smelly\" and \"I feel a breeze\" to S" in {
      (ParsingAsSearch.beamSearchParsing(words("the wumpus is smelly"), Grammar.e0) must beTrue) and
        (ParsingAsSearch.beamSearchParsing(words("I feel a breeze"), Grammar.e0) must beTrue)
    }
    "fail on \"the is wupus smelly\"" in {
      ParsingAsSearch.beamSearchParsing(words("the is wupus smelly"), Grammar.e0) must beFalse
    }
  }
}
