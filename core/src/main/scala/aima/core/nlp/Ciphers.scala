package aima.core.nlp

import scala.annotation.tailrec
import scala.math.Ordering.Double.TotalOrdering

/** Substitution ciphers, the example application of the language models in aima-python (not in the book): a code
  * is a permutation of the alphabet, and a shift cipher rotates the alphabet by n letters (rot13 by 13).
  *
  * @author Donato Meoli
  */
object ShiftCipher {
  val alphabet: String = "abcdefghijklmnopqrstuvwxyz"

  /** The text with each character replaced by f of it. */
  def translate(plaintext: String, f: Char => String): String = plaintext.flatMap(f)

  /** The translation of each character of from into the character of to at the same position, any other
    * character unchanged.
    */
  def maketrans(from: String, to: String): Char => Char = {
    val table = from.zip(to).toMap
    c => table.getOrElse(c, c)
  }

  /** The text encoded by the code, a permutation of the alphabet, in lower and upper case. */
  def encode(plaintext: String, code: String): String =
    plaintext.map(maketrans(alphabet + alphabet.toUpperCase, code + code.toUpperCase))

  /** The text with each letter moved up by n letters. */
  def shiftEncode(plaintext: String, n: Int): String = encode(plaintext, alphabet.drop(n) + alphabet.take(n))

  def rot13(plaintext: String): String = shiftEncode(plaintext, 13)

  /** The 26 encodings of the text by a shift cipher, for n = 0, ..., 25. */
  def allShifts(text: String): List[String] = alphabet.indices.toList.map(n => shiftEncode(text, n))
}

/** A decoder of shift ciphers: of the 26 shifts of the ciphertext, the one whose bigrams of characters are the most
  * probable, by the add-one smoothed bigram model of the canonical training text (ShiftDecoder in aima-python).
  */
final class ShiftDecoder(trainingText: String) {
  val p2: CountingProbDist[String] = CountingProbDist.from(Text.bigrams(Text.canonicalize(trainingText)), default = 1)

  /** The product of the probabilities of the bigrams of the text. */
  def score(plaintext: String): Double = Text.bigrams(plaintext).foldLeft(1.0)((s, b) => s * p2(b))

  def decode(ciphertext: String): String = ShiftCipher.allShifts(ciphertext).maxBy(score)
}

/** A decoder of general substitution ciphers, by best-first search over partial codes (PermutationDecoder in
  * aima-python): a state maps some letters of the canonical ciphertext to plain letters, and a successor maps the
  * unmapped cipher letter most frequent in the training text to one of the plain letters not used yet. The cost of
  * a state is &minus;log P of the ciphertext translated by it (the unmapped letters left as they are), where log P
  * sums the logarithms of the unigram probabilities of its words, of its characters and of its character bigrams,
  * all estimated on the training text; the search returns the first complete code it takes from the frontier.
  *
  * The search is written here, since it is small: the frontier is scanned for the state of least cost (the
  * earliest on ties). aima-python uses the probabilities themselves, &minus;exp(log P), which underflow on long
  * texts, and its bigram model counts pairs of words although it is queried with pairs of characters; here the
  * bigrams are of characters.
  */
final class PermutationDecoder(trainingText: String) {
  val pWords: CountingProbDist[String] = CountingProbDist.from(Text.words(trainingText))
  val p1: CountingProbDist[Char]       = CountingProbDist.from(trainingText.toList)
  val p2: CountingProbDist[String]     = CountingProbDist.from(Text.bigrams(trainingText))

  /** The ciphertext, canonicalized, decoded by the code found. */
  def decode(ciphertext: String): String = {
    val text = Text.canonicalize(ciphertext)
    translate(text, search(text))
  }

  /** The code found for the canonical ciphertext. */
  def search(text: String): Map[Char, Char] = {
    val domain = text.filter(_ != ' ').toList.distinct.sorted

    def cost(code: Map[Char, Char]): Double = -logProbability(translate(text, code))

    @tailrec def loop(frontier: Vector[(Double, Map[Char, Char])], explored: Set[Map[Char, Char]]): Map[Char, Char] =
      if (frontier.isEmpty) Map.empty[Char, Char]
      else {
        val i     = frontier.indices.minBy(k => frontier(k)._1)
        val state = frontier(i)._2
        val rest  = frontier.patch(i, Nil, 1)
        if (state.size >= domain.size) state
        else {
          val cipherChar = domain.filterNot(state.contains).maxBy(c => p1(c))
          val used       = state.values.toSet
          val children = ShiftCipher.alphabet.toList
            .filterNot(used)
            .map(plain => state.updated(cipherChar, plain))
            .filterNot(s => explored.contains(s) || rest.exists(_._2 == s))
          loop(rest ++ children.map(s => (cost(s), s)), explored + state)
        }
      }

    loop(Vector((cost(Map.empty[Char, Char]), Map.empty[Char, Char])), Set.empty[Map[Char, Char]])
  }

  /** The logarithm of the score of the text: of its words, characters and bigrams, slightly smoothed. */
  def logProbability(text: String): Double =
    Text.words(text).map(w => math.log(pWords(w) + 1e-20)).sum +
      text.toList.map(c => math.log(p1(c) + 1e-5)).sum +
      Text.bigrams(text).map(b => math.log(p2(b) + 1e-10)).sum

  private def translate(text: String, code: Map[Char, Char]): String =
    text.map((c: Char) => if (c == ' ') ' ' else code.getOrElse(c, c))
}
