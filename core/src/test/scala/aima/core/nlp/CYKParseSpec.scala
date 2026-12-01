package aima.core.nlp

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class CYKParseSpec extends Specification {

  def words(sentence: String): List[String] = sentence.split(" ").toList

  "SUBSPANS" should {
    "list the spans of 3 words by increasing length" in {
      CYKParse.subspans(3) must beEqualTo(List((1, 1, 2), (2, 2, 3), (1, 1, 3), (1, 2, 3)))
    }
  }

  "CYK-PARSE with the grammar E0" should {
    "parse \"the wumpus is dead\" as a noun phrase and a verb phrase with an adjective" in {
      CYKParse.parse(words("the wumpus is dead"), E0.grammar) must beLike {
        case Some((tree, p)) =>
          tree must beEqualTo(
            Phrase(
              "S",
              List(
                Phrase("NP", List(Phrase("Article", List(Word("the"))), Phrase("Noun", List(Word("wumpus"))))),
                Phrase("VP", List(Phrase("VP", List(Word("is"))), Phrase("Adjective", List(Word("dead")))))
              )
            )
          )
          // 0.90 for S -> NP VP, 0.25 x 0.40 x 0.15 for the NP, 0.05 x (0.40 x 0.10) x 0.05 for the VP
          p must beCloseTo(0.90 * (0.25 * 0.40 * 0.15) * (0.05 * 0.40 * 0.10 * 0.05), 1e-12)
      }
    }
    "parse \"I feel a breeze\" with the object in the verb phrase" in {
      CYKParse.parse(words("I feel a breeze"), E0.grammar).map(_._1) must beSome(
        Phrase(
          "S",
          List(
            Phrase("NP", List(Word("I"))),
            Phrase(
              "VP",
              List(
                Phrase("VP", List(Word("feel"))),
                Phrase("NP", List(Phrase("Article", List(Word("a"))), Phrase("Noun", List(Word("breeze")))))
              )
            )
          )
        ): Tree
      )
    }
    "fill the table for every category of the subspans, such as the NP \"the wumpus\"" in {
      CYKParse(words("the wumpus is dead"), E0.grammar).get(("NP", 1, 2)).fold(0.0)(_._2) must
        beCloseTo(0.25 * 0.40 * 0.15, 1e-12)
    }
    "find no sentence in \"the the\"" in {
      CYKParse.parse(words("the the"), E0.grammar) must beNone
    }
  }

  "the edge cases of CYK-PARSE" should {
    "find no parse of the empty sentence and of a word not in the lexicon" in {
      CYKParse.parse(Nil, E0.grammar) must beNone
      CYKParse.parse(words("the xyzzy is dead"), E0.grammar) must beNone
    }
    "parse a single word only as a category of the lexicon" in {
      CYKParse.subspans(1) must beEmpty
      CYKParse.parse(words("wumpus"), E0.grammar, "S") must beNone
    }
  }
}
