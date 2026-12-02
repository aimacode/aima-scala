package aima.core.nlp

import org.specs2.mutable.Specification

/** The edge cases of natural language processing: an empty text, a single word or character, words and symbols
  * unknown to the models, no results and shifts of 0.
  *
  * @author Donato Meoli
  */
class NlpEdgeCasesSpec extends Specification {

  // a grammar in which a sentence can be a single noun
  val oneWord: Grammar = Grammar("one word", Grammar.rulesOf("S" -> "Noun"), Grammar.lexiconOf("Noun" -> "dog"))

  "A parse tree" should {
    "have the word of a tree of one word, and no words without constituents" in {
      (Phrase("S", List(Word("dog"))).words must_== List("dog")) and (Phrase("S", Nil).words must beEmpty)
    }
  }

  "Parsing" should {
    "parse a sentence of one word with a chart" in {
      ChartParse.parses(oneWord, List("dog")) must haveSize(1)
    }
    "reduce a single word to a sentence by search, and nothing to it without words" in {
      (ParsingAsSearch.astarSearchParsing(List("dog"), oneWord) must beTrue) and
        (ParsingAsSearch.beamSearchParsing(List("dog"), oneWord) must beTrue) and
        (ParsingAsSearch.astarSearchParsing(Nil, oneWord) must beFalse)
    }
  }

  "A grammar" should {
    "have no rewritings for a category it does not know, and no category for a word it does not know" in {
      (Grammar.e0.rewritesFor("Zorp") must beEmpty) and (Grammar.e0.isa("zorp", "Noun") must beFalse) and
        (ProbGrammar.eProb.rewritesFor("Zorp") must beEmpty) and (ProbGrammar.eProb.isa("zorp", "Noun") must beFalse)
    }
    "read no tokens from a blank text, and no words without a lexicon" in {
      (Grammar.tokenize("   ") must beEmpty) and (Grammar("empty", Map.empty, Map.empty).categories must beEmpty)
    }
  }

  "The n-gram models" should {
    "count nothing without words, or with words shorter than n" in {
      (NgramCharModel(2, Nil).counts.nObs must_== 0) and (NgramCharModel(3, List("a")).counts.dictionary must beEmpty)
    }
    "give probability 0 to an n-gram never seen" in {
      NgramWordModel(2, List("a", "b", "c"))(List("x", "y")) must_== 0.0
    }
    "give probability 0 to a pair of characters never seen, and its share to a pair seen" in {
      // the model of "ab" counts the bigrams " a" and "ab", the blank marking the beginning of the word
      val model = NgramCharModel(2, List("ab"))
      (model(List('x', 'y')) must_== 0.0) and (model(List('a', 'b')) must_== 0.5)
    }
  }

  "Viterbi segmentation" should {
    "keep a single word of the model whole" in {
      ViterbiSegmentation("word", w => if (w == "word") 0.5 else 0.0) must_== ((List("word"), 0.5))
    }
    "split a text of words unknown to the model into characters, with probability 0" in {
      ViterbiSegmentation("xyz", _ => 0.0) must_== ((List("x", "y", "z"), 0.0))
    }
  }

  "HITS" should {
    val index   = Map("A" -> Page("A", Nil, Nil), "B" -> Page("B", Nil, Nil))
    val content = Map("A" -> "a page on philosophy", "B" -> "a page on cooking")
    "return no pages for a query that no page contains" in {
      Hits("astronomy", index, content) must beEmpty
    }
    "give a single page without links the scores 0" in {
      Hits("philosophy", index, content) must_== Map("A" -> Page("A", Nil, Nil, 0.0, 0.0))
    }
  }

  "The information retrieval system" should {
    "return no results when 0 are asked for" in {
      val system = IRSystem.withStopwords("the a").indexDocument("the dog barks", "dog.txt")
      (system.query("dog", 0) must beEmpty) and (system.query("dog") must haveSize(1))
    }
  }

  "The decoders" should {
    "leave a text as it is with a shift of 0 or of the whole alphabet" in {
      (ShiftCipher.shiftEncode("hello", 0) must_== "hello") and (ShiftCipher.shiftEncode("hello", 26) must_== "hello")
    }
    "decode the empty text as the empty text" in {
      (new ShiftDecoder("the quick brown fox").decode("") must_== "") and
        (new PermutationDecoder("the quick brown fox").decode("") must_== "")
    }
    "decode a single letter as a single letter" in {
      new PermutationDecoder("the quick brown fox").decode("q").length must_== 1
    }
  }
}
