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

  "The inside algorithm" should {
    import ProbGrammar.{eProb, eProbChomsky}

    "give the probability of CYK-PARSE to a sentence with a single parse tree" in {
      val sentence = words("the robot is good")
      val inside   = InsideAlgorithm(sentence, eProbChomsky)
      (CYKParse.parse(sentence, eProbChomsky.toCNF).map(_._2) must beSome(beCloseTo(inside, 1e-15))) and
        (inside must beCloseTo(1 * (0.6 * 0.5 * 0.4) * (0.5 * 0.5 * 0.5), 1e-15))
    }
    "convert a grammar that is not in CNF first: \"he is\" has the one parse NP -> Pronoun, VP -> Verb" in {
      InsideAlgorithm(words("he is"), eProb) must beCloseTo(0.6 * (0.2 * 0.3) * (0.3 * 0.5), 1e-15)
    }
    "sum the two trees in which the PP attaches to the VP or to the NP" in {
      val (he, is, theRobot) = (0.2 * 0.3, 0.3 * 0.5, 0.15 * 0.5 * 0.4)
      val pp                 = 1 * 0.3 * (0.15 * 0.5 * 0.2)
      val vpAttachment       = 0.15 * (0.2 * is * theRobot) * pp
      val npAttachment       = 0.2 * is * (0.15 * theRobot * pp)
      InsideAlgorithm(words("he is the robot in the fence"), eProb) must
        beCloseTo(0.6 * he * (vpAttachment + npAttachment), 1e-20)
    }
    "give 0 to a sentence that the grammar does not generate" in {
      InsideAlgorithm(words("is he"), eProb) must_== 0.0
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
