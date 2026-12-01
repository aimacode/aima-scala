package aima.core.nlp

import aima.core.probability.Distribution

import scala.annotation.tailrec
import scala.util.Random

/** A probability distribution estimated by counting observations, as the CountingProbDist of aima-python: the
  * dictionary holds the count of each value observed, plus default for smoothing (add-one smoothing with
  * default = 1), and nObs is the sum of the dictionary. The probability of a value not observed is
  * default / (nObs + default), the one it would have if it were added to the dictionary.
  *
  * Section 22.1 (3rd edition; 23.1 in the 4th edition).
  *
  * @author Donato Meoli
  */
final case class CountingProbDist[A](dictionary: Map[A, Int], nObs: Int, default: Int) {

  /** The distribution with one more observation of o. */
  def add(o: A): CountingProbDist[A] = {
    val seen = smoothFor(o)
    seen.copy(dictionary = seen.dictionary.updated(o, seen.dictionary(o) + 1), nObs = seen.nObs + 1)
  }

  def addAll(observations: Iterable[A]): CountingProbDist[A] = observations.foldLeft(this)((d, o) => d.add(o))

  /** The distribution with o among the possible values, with count default if it was not observed yet. */
  def smoothFor(o: A): CountingProbDist[A] =
    if (dictionary.contains(o)) this else copy(dictionary = dictionary.updated(o, default), nObs = nObs + default)

  /** The estimate of the probability of o. */
  def apply(o: A): Double = dictionary.get(o) match {
    case Some(count) => count.toDouble / nObs
    case None        => if (nObs + default == 0) 0.0 else default.toDouble / (nObs + default)
  }

  /** The (count, value) pairs of the n most frequent values, the larger value first on equal counts. */
  def top(n: Int)(implicit ordering: Ordering[A]): List[(Int, A)] =
    dictionary.toList
      .map(_.swap)
      .sortWith((a, b) => a._1 > b._1 || (a._1 == b._1 && ordering.gt(a._2, b._2)))
      .take(n)

  /** A value drawn with probability proportional to its count. */
  def sample(random: Random): A = Distribution.sample(dictionary.toList.map { case (o, c) => (o, c.toDouble) }, random)

  /** n values drawn independently. */
  def samples(n: Int, random: Random): List[A] = List.fill(n)(sample(random))
}

object CountingProbDist {
  def empty[A](default: Int = 0): CountingProbDist[A] = CountingProbDist(Map.empty[A, Int], 0, default)

  def from[A](observations: Iterable[A], default: Int = 0): CountingProbDist[A] = empty[A](default).addAll(observations)
}

/** An n-gram model over tokens (words or characters): the distribution of the n-grams, and for each (n &minus; 1)-gram
  * the distribution of the token that follows it, P(w<sub>n</sub> | w<sub>1</sub>, ..., w<sub>n&minus;1</sub>).
  *
  * Section 22.1 (3rd edition; 23.1 in the 4th edition), following the NgramWordModel and NgramCharModel of
  * aima-python.
  */
final case class NgramModel[A](n: Int, counts: CountingProbDist[List[A]], condProb: Map[List[A], CountingProbDist[A]]) {

  /** The estimate of the probability of the n-gram. */
  def apply(ngram: List[A]): Double = counts(ngram)

  def top(k: Int)(implicit ordering: Ordering[List[A]]): List[(Int, List[A])] = counts.top(k)

  /** The model with one more observation of the n-gram. */
  def add(ngram: List[A]): NgramModel[A] = {
    val context = ngram.init
    copy(
      counts = counts.add(ngram),
      condProb = condProb.updated(context, condProb.getOrElse(context, CountingProbDist.empty[A]()).add(ngram.last))
    )
  }

  /** The model with the n-grams of the tokens, by a sliding window. */
  def addSequence(tokens: List[A]): NgramModel[A] = tokens.sliding(n).filter(_.size == n).foldLeft(this)(_ add _)

  /** A sequence of count tokens: a random n-gram, then each token drawn given the n &minus; 1 tokens before it.
    * When those tokens were never followed by anything, a new random n-gram follows them.
    */
  def samples(count: Int, random: Random): List[A] = {
    @tailrec def extend(output: Vector[A]): Vector[A] =
      if (output.size >= count) output
      else
        extend(condProb.get(output.takeRight(n - 1).toList) match {
          case Some(next) => output :+ next.sample(random)
          case None       => output ++ counts.sample(random)
        })
    extend(counts.sample(random).toVector).take(count).toList
  }
}

object NgramModel {
  def empty[A](n: Int): NgramModel[A] = NgramModel(n, CountingProbDist.empty[List[A]](), Map.empty[List[A], CountingProbDist[A]])
}

/** The unigram model of words, a counting distribution over them (UnigramWordModel in aima-python). */
object UnigramWordModel {
  def apply(words: List[String], default: Int = 0): CountingProbDist[String] = CountingProbDist.from(words, default)
}

/** The n-gram model of a sequence of words (NgramWordModel in aima-python). */
object NgramWordModel {
  def apply(n: Int, words: List[String]): NgramModel[String] = NgramModel.empty[String](n).addSequence(words)
}

/** The n-gram model of the characters of each word, preceded by a blank that marks its beginning (NgramCharModel in
  * aima-python).
  */
object NgramCharModel {
  def apply(n: Int, words: List[String]): NgramModel[Char] =
    words.foldLeft(NgramModel.empty[Char](n))((model, word) => model.addSequence((" " + word).toList))
}

/** The unigram model of the characters of the words (UnigramCharModel in aima-python). */
object UnigramCharModel {
  def apply(words: List[String]): CountingProbDist[Char] = CountingProbDist.from(words.flatMap(_.toList))
}

/** The text utilities of aima-python: words, canonical text and bigrams of characters.
  *
  * Section 22.1 (3rd edition; 23.1 in the 4th edition).
  */
object Text {
  private val wordPattern = "[a-z0-9]+".r

  /** The words of the text, in lower case, ignoring punctuation. */
  def words(text: String): List[String] = wordPattern.findAllIn(text.toLowerCase).toList

  /** The words of the text joined by single blanks. */
  def canonicalize(text: String): String = words(text).mkString(" ")

  /** The pairs of consecutive characters of the text. */
  def bigrams(text: String): List[String] = text.toList.sliding(2).filter(_.length == 2).map(_.mkString).toList
}

/** The most probable segmentation of a string of characters into words, by dynamic programming (the Viterbi
  * algorithm): best(i) is the probability of the best segmentation of the first i characters, the maximum over
  * the last word w of P(w) best(i &minus; |w|), and words(i) is that last word. P is a unigram model of words.
  *
  * Section 22.1 (3rd edition; 23.1 in the 4th edition), following the viterbi_segment of
  * aima-python: on equal probabilities the shorter last word wins.
  */
object ViterbiSegmentation {

  def apply(text: String, p: String => Double): (List[String], Double) = {
    val n       = text.length
    val initial = (Vector(1.0) ++ Vector.fill(n)(0.0), Vector("") ++ text.toVector.map(_.toString))
    val (best, words) = (1 to n).foldLeft(initial) {
      case ((bestSoFar, wordsSoFar), i) =>
        (0 until i).foldLeft((bestSoFar, wordsSoFar)) {
          case ((b, ws), j) =>
            val w     = text.substring(j, i)
            val score = p(w) * b(j)
            if (score >= b(i)) (b.updated(i, score), ws.updated(i, w)) else (b, ws)
        }
    }

    @tailrec def recover(i: Int, sequence: List[String]): List[String] =
      if (i > 0) recover(i - words(i).length, words(i) :: sequence) else sequence

    (recover(n, Nil), best(n))
  }
}
