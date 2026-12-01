package aima.core.nlp

import org.specs2.mutable.Specification

import scala.math.Ordering.Implicits.seqOrdering
import scala.util.Random

/**
 * @author Donato Meoli
 */
class NgramModelsSpec extends Specification {

  val wordSeq: List[String] = Text.words(FlatlandExcerpt.text)

  "The word models of section 1 of Flatland" should {
    val p1 = UnigramWordModel(wordSeq)
    val p2 = NgramWordModel(2, wordSeq)
    val p3 = NgramWordModel(3, wordSeq)

    "have 736 words" in {
      wordSeq must haveSize(736)
    }
    "give the most frequent words" in {
      p1.top(5) must beEqualTo(List((37, "the"), (24, "of"), (24, "and"), (22, "a"), (21, "you")))
    }
    "give the most frequent bigrams and trigrams" in {
      (p2.top(5) must beEqualTo(
        List(
          (9, List("of", "the")),
          (7, List("on", "the")),
          (6, List("you", "will")),
          (5, List("your", "eye")),
          (5, List("the", "table"))
        )
      )) and
        (p3.top(2) must beEqualTo(List((5, List("of", "the", "table")), (5, List("a", "straight", "line")))))
    }
    "estimate the probabilities by the counts" in {
      (p1("the") must beCloseTo(37.0 / 736.0, 1e-12)) and
        (p2(List("of", "the")) must beCloseTo(9.0 / 735.0, 1e-12)) and
        (p1("went") must beCloseTo(0.0, 1e-12))
    }
    "give the conditional distributions of the next word" in {
      (p2.condProb.get(List("went")) must beNone) and
        (p3.condProb(List("a", "straight")).dictionary must beEqualTo(Map("line" -> 5)))
    }
    "generate sequences of the given length" in {
      val random = new Random(1L)
      (p1.samples(10, random) must haveSize(10)) and (p2.samples(10, random) must haveSize(10)) and
        (p3.samples(10, random) must haveSize(10))
    }
  }

  "The word models of small texts" should {
    "count the words and their n-grams" in {
      (UnigramWordModel(Text.words("unigram")).dictionary must beEqualTo(Map("unigram" -> 1))) and
        (NgramWordModel(2, Text.words("bigram text")).counts.dictionary must beEqualTo(Map(List("bigram", "text") -> 1))) and
        (NgramWordModel(3, Text.words("test trigram text here")).counts.dictionary.keySet must beEqualTo(
          Set(List("test", "trigram", "text"), List("trigram", "text", "here"))
        ))
    }
  }

  "The character models" should {
    "count the characters of the words" in {
      val p1 = UnigramCharModel(Text.words("test unigram"))
      (p1.dictionary must haveSize(10)) and (p1.dictionary('t') must beEqualTo(2)) and
        ("testunigram".toCharArray.toList.forall(p1.dictionary.contains) must beTrue)
    }
    "count the characters of the words with the blank before each word" in {
      val p1 = NgramCharModel(1, Text.words("alpha beta"))
      (p1.counts.dictionary must haveSize(8)) and
        ("alpha beta".toCharArray.toList.forall(c => p1.counts.dictionary.contains(List(c))) must beTrue)
    }
    "count the bigrams and trigrams of characters" in {
      val bigrams  = List(" b", "bi", "ig", "gr", "ra", "am").map(_.toList)
      val trigrams = List(" tr", "tri", "rig", "igr", "gra", "ram").map(_.toList)
      (NgramCharModel(2, Text.words("bigram")).counts.dictionary must beEqualTo(bigrams.map(b => (b, 1)).toMap)) and
        (NgramCharModel(2, Text.words("bigram bigram")).counts.dictionary must beEqualTo(bigrams.map(b => (b, 2)).toMap)) and
        (NgramCharModel(3, Text.words("trigram")).counts.dictionary must beEqualTo(trigrams.map(t => (t, 1)).toMap)) and
        (NgramCharModel(3, Text.words("trigram trigram trigram")).counts.dictionary must beEqualTo(
          trigrams.map(t => (t, 3)).toMap
        ))
    }
  }

  "A counting distribution" should {
    "estimate the probabilities of the faces of a die within 1/7 and 1/5 after 10000 throws" in {
      val faces  = List('1', '2', '3', '4', '5', '6')
      val random = new Random(2L)
      val d      = CountingProbDist.from(List.fill(10000)(faces(random.nextInt(6))))
      faces.map(d(_)).forall(p => p >= 1.0 / 7.0 && p <= 1.0 / 5.0) must beTrue
    }
    "smooth the counts with the default" in {
      val d = CountingProbDist.from(List("a", "a", "b"), default = 1)
      (d.dictionary must beEqualTo(Map("a" -> 3, "b" -> 2))) and (d("a") must beCloseTo(0.6, 1e-12)) and
        (d("c") must beCloseTo(1.0 / 6.0, 1e-12))
    }
  }

  "The Viterbi segmentation with the unigram model of section 1 of Flatland" should {
    val p = UnigramWordModel(wordSeq)

    "segment \"astraightlineuponthewater\"" in {
      val (segmentation, probability) = ViterbiSegmentation("astraightlineuponthewater", w => p(w))
      (segmentation must beEqualTo(List("a", "straight", "line", "upon", "the", "water"))) and
        (probability must beCloseTo(7.527917546625396e-13, 1e-18))
    }
    "segment two more texts without spaces" in {
      (ViterbiSegmentation("itisimpossibletodistinguishonefigurefromanother", w => p(w))._1 must beEqualTo(
        List("it", "is", "impossible", "to", "distinguish", "one", "figure", "from", "another")
      )) and
        (ViterbiSegmentation("youwillseeastraightline", w => p(w))._1 must beEqualTo(
          List("you", "will", "see", "a", "straight", "line")
        ))
    }
  }

  "the edge cases of the counting distributions and of the segmentation" should {
    "give probability 0 to everything when nothing was observed" in {
      CountingProbDist.empty[String]()("a") must beEqualTo(0.0)
    }
    "give probability 0 to an unseen value without smoothing, and 1 to the only value seen" in {
      val d = CountingProbDist.from(List("a", "a"))
      d("b") must beEqualTo(0.0)
      d("a") must beEqualTo(1.0)
    }
    "segment the empty text into no words with probability 1" in {
      ViterbiSegmentation("", _ => 0.5) must beEqualTo((Nil, 1.0))
    }
    "count no n-gram in a text shorter than n" in {
      NgramWordModel(3, List("one", "two")).counts.nObs must beEqualTo(0)
    }
  }
}
