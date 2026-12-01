package aima.core.exercises

import aima.core.nlp.{FlatlandExcerpt, NgramWordModel, Text, UnigramWordModel, ViterbiSegmentation}
import org.specs2.mutable.Specification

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
}
