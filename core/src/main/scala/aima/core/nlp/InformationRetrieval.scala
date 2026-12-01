package aima.core.nlp

import scala.math.Ordering.Double.TotalOrdering

/**
 * The metadata of an indexed document: its title (the first line), its url and its number of words.
 *
 * @author Donato Meoli
 */
final case class Document(title: String, url: String, nWords: Int)

/** A very simple information retrieval system: the index maps each word, stopwords excluded, to the number of its
  * occurrences in each document (by position in documents), and a query returns the best documents by the sum
  * over the query words of log(1 + count) / log(1 + number of words of the document).
  *
  * Section 22.3 (3rd edition; not in the 4th edition), following the IRSystem of aima-python. The candidates are
  * the documents that contain the query word with the fewest documents, and the results are (score, document)
  * pairs by decreasing score, the later document first on equal scores. The special query "learn:", which runs a
  * shell command in aima-python, is not supported.
  */
final case class IRSystem(stopwords: Set[String], index: Map[String, Map[Int, Int]], documents: Vector[Document]) {

  /** The system with the document indexed, the first line of the text as its title. */
  def indexDocument(text: String, url: String): IRSystem = {
    val docWords = Text.words(text)
    val docId    = documents.size
    val counts   = docWords.filterNot(stopwords).groupMapReduce(w => w)(_ => 1)(_ + _)
    val updated = counts.foldLeft(index) {
      case (idx, (word, count)) => idx.updated(word, idx.getOrElse(word, Map.empty[Int, Int]).updated(docId, count))
    }
    IRSystem(stopwords, updated, documents :+ Document(text.takeWhile(_ != '\n').trim, url, docWords.size))
  }

  /** The system with the (text, url) documents indexed in order. */
  def indexCollection(docs: List[(String, String)]): IRSystem =
    docs.foldLeft(this) { case (system, (text, url)) => system.indexDocument(text, url) }

  /** The n best (score, document) pairs for the query. */
  def query(queryText: String, n: Int = 10): List[(Double, Int)] =
    Text.words(queryText).filterNot(stopwords) match {
      case Nil => Nil
      case qWords =>
        val shortest = qWords.minBy(w => postings(w).size)
        postings(shortest).keys.toList
          .map(d => (totalScore(qWords, d), d))
          .sortBy { case (score, d) => (-score, -d) }
          .take(n)
    }

  /** The score of the word for the document. */
  def score(word: String, docId: Int): Double =
    math.log(1.0 + postings(word).getOrElse(docId, 0)) / math.log(1.0 + documents(docId).nWords)

  def totalScore(words: List[String], docId: Int): Double = words.map(score(_, docId)).sum

  private def postings(word: String): Map[Int, Int] = index.getOrElse(word, Map.empty[Int, Int])
}

object IRSystem {

  /** An empty system with the words of the text as stopwords ("the a of" in aima-python). */
  def withStopwords(stopwords: String): IRSystem =
    new IRSystem(Text.words(stopwords).toSet, Map.empty[String, Map[Int, Int]], Vector.empty[Document])
}
