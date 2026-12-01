package aima.core.nlp

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class InformationRetrievalSpec extends Specification {

  // five short manual pages, in place of the Unix manual pages of aima-data
  val documents: List[(String, String)] = List(
    "rm - remove files or directories\nrm removes each specified file. By default, it does not remove directories." -> "rm",
    "cp - copy files and directories\nCopy the source file to the destination file, or copy many files into a directory." -> "cp",
    "mv - move or rename files\nRename the source file to the destination, or move files into a directory." -> "mv",
    ("shred - overwrite a file to hide its contents, and optionally delete it\n" +
      "Overwrite the file repeatedly, then remove it if asked.") -> "shred",
    "wc - print newline, word, and byte counts for each file\nPrint the word count and the line count of each file." -> "wc"
  )

  val system: IRSystem = IRSystem.withStopwords("how do i the a of").indexCollection(documents)

  def checkResults(results: List[(Double, Int)], expected: List[(Double, Int)]) =
    (results.map(_._2) must beEqualTo(expected.map(_._2))) and
      (results.zip(expected).forall { case ((s, _), (e, _)) => math.abs(s - e) < 1e-9 } must beTrue)

  "The information retrieval system" should {
    "index the documents with their titles and numbers of words" in {
      system.documents.map(d => (d.title, d.nWords)) must beEqualTo(
        Vector(
          ("rm - remove files or directories", 17),
          ("cp - copy files and directories", 20),
          ("mv - move or rename files", 18),
          ("shred - overwrite a file to hide its contents, and optionally delete it", 21),
          ("wc - print newline, word, and byte counts for each file", 21)
        )
      )
    }
    "answer \"how do I remove a file\" with rm and shred" in {
      checkResults(system.query("how do I remove a file"), List((0.6199062332840658, 0), (0.5796618766207392, 3)))
    }
    "answer \"copy a directory\" with cp, \"word count\" with wc and \"delete\" with shred" in {
      checkResults(system.query("copy a directory"), List((0.683010746090859, 1))) and
        checkResults(system.query("word count"), List((0.7108361048063275, 4))) and
        checkResults(system.query("delete"), List((0.2242438242175754, 3)))
    }
    "answer nothing to a query made of stopwords or of unknown words" in {
      (system.query("how do i") must beEmpty) and (system.query("philosophy") must beEmpty)
    }
    "return at most n results" in {
      system.query("file", 2) must haveSize(2)
    }
  }
}
