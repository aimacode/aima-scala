package aima.core.exercises

import aima.core.learning.{DataSet, Ensembles, NaiveBayes}
import aima.core.nlp.{FlatlandExcerpt, NgramCharModel, NgramWordModel, Text, UnigramWordModel, ViterbiSegmentation}
import aima.data.AimaTestData
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises of chapter 22 (Natural Language Processing) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises22Spec extends Specification {

  val words: List[String] = Text.words(FlatlandExcerpt.text)

  // 22-Natural-Language-Processing/ex_1
  "ch22_ex1: n-gram models of Flatland count every n-gram, generate seen words, and fit better as n grows" in {
    val models = List(1, 2, 3).map(n => NgramWordModel(n, words))
    models.zip(List(1, 2, 3)).forall { case (m, n) => m.counts.nObs == words.size - n + 1 } must beTrue
    val vocabulary = words.toSet
    models.forall(m => m.samples(50, new Random(221L)).forall(vocabulary.contains)) must beTrue
    // the perplexity of the training text from its third word on
    val positions = (2 until words.size).toList
    def perplexity(p: Int => Double): Double = math.exp(-positions.map(i => math.log(p(i))).sum / positions.size)
    val unigram = perplexity(i => models(0)(List(words(i))))
    val bigram  = perplexity(i => models(1).condProb(List(words(i - 1)))(words(i)))
    val trigram = perplexity(i => models(2).condProb(List(words(i - 2), words(i - 1)))(words(i)))
    unigram must beGreaterThan(bigram)
    bigram must beGreaterThan(trigram)
  }

  // 22-Natural-Language-Processing/ex_2
  "ch22_ex2: Viterbi segmentation of a concatenated phrase returns words of the vocabulary that spell it" in {
    val unigram = UnigramWordModel(words)
    val phrase  = words.slice(20, 26)
    val text    = phrase.mkString
    val (segmented, p) = ViterbiSegmentation(text, unigram(_))
    segmented.mkString must beEqualTo(text)
    segmented.forall(w => unigram(w) > 0.0) must beTrue
    p must beGreaterThan(0.0)
  }

  // 22-Natural-Language-Processing/ex_3
  "ch22_ex3: the counts of the words of Flatland decrease with the rank, as Zipf's law with the least-squares exponent" in {
    val top = UnigramWordModel(Text.words(AimaTestData.flatland)).top(200).map(_._1)
    top.zip(top.drop(1)).forall { case (f1, f2) => f2 <= f1 } must beTrue
    // log f = c - alpha log r, by least squares
    val xs    = top.indices.map(r => math.log(r + 1.0))
    val ys    = top.map(f => math.log(f.toDouble))
    val (mx, my) = (xs.sum / xs.size, ys.sum / ys.size)
    val alpha = -xs.zip(ys).map { case (x, y) => (x - mx) * (y - my) }.sum / xs.map(x => (x - mx) * (x - mx)).sum
    def sse(a: Double): Double = xs.zip(ys).map { case (x, y) => math.pow(y - (my + a * mx - a * x), 2) }.sum
    alpha must beBetween(0.5, 1.5)
    List(-0.2, -0.05, 0.05, 0.2).forall(d => sse(alpha) < sse(alpha + d)) must beTrue
  }

  // 22-Natural-Language-Processing/ex_4
  "ch22_ex4: letter-bigram models tell two authors apart" in {
    val zola    = Text.words(AimaTestData.zola).drop(500)
    val authors = List(Text.words(AimaTestData.flatland), zola)
    val models  = authors.map(ws => NgramCharModel(2, ws.take(10000)))
    // the log probability of the words with add-one smoothing over 37 characters
    def logProbability(model: aima.core.nlp.NgramModel[Char], ws: List[String]): Double =
      ws.map { w =>
        val text = " " + w
        (1 until text.length).map { i =>
          val dist  = model.condProb.get(List(text.charAt(i - 1)))
          val count = dist.flatMap(_.dictionary.get(text.charAt(i))).getOrElse(0)
          val total = dist.map(_.nObs).getOrElse(0)
          math.log((count + 1.0) / (total + 37.0))
        }.sum
      }.sum
    authors.zipWithIndex.forall {
      case (ws, a) =>
        (0 until 3).forall { k =>
          val held   = ws.slice(12000 + 1000 * k, 12500 + 1000 * k)
          val scores = models.map(m => logProbability(m, held))
          scores.indexOf(scores.max) == a
        }
    } must beTrue
  }

  // 22-Natural-Language-Processing/ex_5
  "ch22_ex5: naive Bayes filters spam better than the majority class" in {
    val spam = List("win money now", "cheap money offer", "win a free prize now", "free offer click now", "cheap prize win",
      "click for free money", "limited offer win cash", "cash prize click")
    val ham = List("meeting at noon tomorrow", "lunch with the team", "project report attached", "see you at the meeting",
      "notes from the project meeting", "the report is ready", "team lunch at noon", "call me about the report",
      "agenda for tomorrow", "draft of the project notes")
    val vocabulary = (spam ++ ham).flatMap(Text.words).distinct.sorted
    def row(text: String, label: String): Map[String, String] = {
      val ws = Text.words(text).toSet
      vocabulary.map(w => w -> (if (ws.contains(w)) "1" else "0")).toMap + ("label" -> label)
    }
    val train = DataSet(spam.take(6).map(row(_, "spam")) ++ ham.take(8).map(row(_, "ham")), vocabulary, "label")
    val test = spam.drop(6).map(row(_, "spam")) ++ ham.drop(8).map(row(_, "ham")) ++
      List(row("free cash now", "spam"), row("report for the team meeting", "ham"))
    val naive    = DataSet.errorRate(NaiveBayes.discrete(train), test, "label")
    val baseline = DataSet.errorRate(Ensembles.pluralityLearner(train), test, "label")
    naive must beLessThan(baseline)
  }
}
