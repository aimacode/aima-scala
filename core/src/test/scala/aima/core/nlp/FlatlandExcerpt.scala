package aima.core.nlp

import aima.data.AimaTestData

/** A small corpus for the tests of the language models: section 1 of Flatland (Edwin A. Abbott, 1884, in the
  * public domain), cut from the flatland.txt of aima-data, which the tests of aima-python use whole.
  *
  * @author Donato Meoli
  */
object FlatlandExcerpt {
  private val start: String = "SECTION 1  Of the Nature of Flatland"
  private val end: String   = "SECTION 2  Of the Climate and Houses in Flatland"

  val text: String = {
    val book = AimaTestData.flatland
    val from = book.indexOf(start)
    val to   = book.indexOf(end)
    require(from >= 0 && to > from, "section 1 of Flatland not found in flatland.txt")
    // the lines without their trailing blanks, as the section was typed into the tests before aima-data
    book.substring(from + start.length, to).trim.split("\n").toList.map(_.replaceAll("\\s+$", "")).mkString("\n")
  }
}
