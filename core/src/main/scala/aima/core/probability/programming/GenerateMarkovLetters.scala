package aima.core.probability.programming

import aima.core.probability.Distribution
import aima.core.probability.programming.RandomDistributions._

import scala.annotation.tailrec
import scala.util.Random

/** A letter bigram model: the distribution of the first letter (MARKOV-INITIAL) and, for each letter, the
  * distribution of the letter that follows it (MARKOV-TRANSITION).
  *
  * @author Donato Meoli
  */
final case class LetterBigramModel(initial: Map[Char, Double], transition: Map[Char, Map[Char, Double]])

object LetterBigramModel {

  /** The frequencies of first letters and of pairs of consecutive letters in the given words (in lowercase; the
    * words with characters other than the letters a to z are skipped).
    */
  def fromWords(words: Seq[String]): LetterBigramModel = {
    val clean = words.map(_.toLowerCase).filter(w => w.nonEmpty && w.forall(c => c >= 'a' && c <= 'z'))
    val pairs = clean.flatMap { w =>
      val cs = w.toList
      cs.zip(cs.tail)
    }
    LetterBigramModel(
      frequencies(clean.map(_.head)),
      pairs.groupBy(_._1).map { case (a, ps) => (a, frequencies(ps.map(_._2))) }
    )
  }

  private def frequencies(letters: Seq[Char]): Map[Char, Double] =
    Distribution.normalize(letters.groupBy(identity).map { case (c, occurrences) => (c, occurrences.size.toDouble) })
}

/**
  * <pre>
  * function GENERATE-MARKOV-LETTERS(&lambda;) returns a vector of letters
  *   n ~ Poisson(&lambda;)
  *   letters &larr; [ ]
  *   letter_probs &larr; MARKOV-INITIAL()
  *   for i = 1 to n do
  *     letters[i] ~ Categorical(letter_probs)
  *     letter_probs &larr; MARKOV-TRANSITION(letters[i])
  *   return letters
  * </pre>
  *
  * Figure 15.15 in the 4th edition (not in the 3rd edition).
  *
  * MARKOV-INITIAL and MARKOV-TRANSITION are those of the given bigram model, e.g., one estimated from a list of
  * English words; after a letter with no recorded successor the next letter is drawn from MARKOV-INITIAL again.
  */
object GenerateMarkovLetters {

  def apply(lambda: Double, model: LetterBigramModel, random: Random): List[Char] = {
    val n = poisson(lambda, random)

    @tailrec def loop(i: Int, letterProbs: Map[Char, Double], letters: List[Char]): List[Char] =
      if (i > n) letters.reverse
      else {
        val letter = categorical(letterProbs.toList.sortBy(_._1), random)
        loop(i + 1, model.transition.getOrElse(letter, model.initial), letter :: letters)
      }

    loop(1, model.initial, Nil)
  }
}
