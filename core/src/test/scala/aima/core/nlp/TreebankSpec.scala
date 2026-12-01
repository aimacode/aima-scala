package aima.core.nlp

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class TreebankSpec extends Specification {

  "The annotated tree of figure 23.8" should {
    val tree = Treebank.sentenceTree

    "read the sentence, without the traces" in {
      Treebank.sentence(tree).mkString(" ") must beEqualTo("Her eyes were glazed as if she did n't hear or even see him .")
    }
    "have an S at the root, with the subject NP-2, the VP and the full stop" in {
      tree must beLike {
        case Phrase("S", List(Phrase("NP-2", subject), Phrase("VP", _), Word("."))) =>
          subject must beEqualTo(List(Word("Her"), Word("eyes")))
      }
    }
    "link the trace *-1 to [NP-1 him] and the trace *-2 to [NP-2 Her eyes]" in {
      Treebank.traces(tree) must beEqualTo(Map(1 -> List("him"), 2 -> List("Her", "eyes")))
    }
    "contain three traces among its words" in {
      tree.words.filter(Treebank.isTrace) must beEqualTo(List("*-2", "*-1", "*-1"))
    }
  }

  "The treebank reader" should {
    "read words and nested phrases" in {
      Treebank.parse("(S (NP I) (VP feel (NP a breeze)))") must beSome(
        Phrase(
          "S",
          List(
            Phrase("NP", List(Word("I"))),
            Phrase("VP", List(Word("feel"), Phrase("NP", List(Word("a"), Word("breeze")))))
          )
        ): Tree
      )
    }
    "reject unbalanced parentheses and text after the tree" in {
      Treebank.parse("(S (NP I)") must beNone
      Treebank.parse("(S I) more") must beNone
    }
    "find the index of NP-2 and *-1, and none in SBAR-ADV" in {
      Treebank.labelIndex("NP-2") must beSome(2)
      Treebank.labelIndex("*-1") must beSome(1)
      Treebank.labelIndex("SBAR-ADV") must beNone
    }
  }
}
