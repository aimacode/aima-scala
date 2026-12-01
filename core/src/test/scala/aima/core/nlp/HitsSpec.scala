package aima.core.nlp

import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering

/**
 * @author Donato Meoli
 */
class HitsSpec extends Specification {

  val testHtml: String =
    """Keyword String 1: A man is a male human.
      |Keyword String 2: Like most other male mammals, a man inherits an
      |X from his mom and a Y from his dad.
      |Links:
      |href="https://google.com.au"
      |< href="/wiki/TestThing" > href="/wiki/TestBoy"
      |href="/wiki/TestLiving" href="/wiki/TestMan" >""".stripMargin

  val testHtml2: String = "a mom and a dad"

  val testHtml3: String =
    """<!DOCTYPE html>
      |<html>
      |<head>
      |<title>Page Title</title>
      |</head>
      |<body>
      |<p>AIMA book</p>
      |</body>
      |</html>""".stripMargin

  // the pages of the tests of aima-python, with their hub and authority scores
  val index: Map[String, Page] = List(
    Page("A", List("B", "C", "E"), List("D"), 1.0, 6.0),
    Page("B", List("E"), List("A", "C", "D"), 2.0, 5.0),
    Page("C", List("B", "E"), List("A", "D"), 3.0, 4.0),
    Page("D", List("A", "B", "C", "E"), Nil, 4.0, 3.0),
    Page("E", Nil, List("A", "B", "C", "D", "F"), 5.0, 2.0),
    Page("F", List("E"), Nil, 6.0, 1.0)
  ).map(p => (p.address, p)).toMap

  val content: Map[String, String] =
    Map("A" -> testHtml, "B" -> testHtml2, "C" -> testHtml, "D" -> testHtml2, "E" -> testHtml, "F" -> testHtml2)

  "The links of the pages" should {
    "give the inlinks of a page from the outlinks of the others" in {
      (Hits.determineInlinks(index("A"), index) must beEqualTo(List("B", "C", "E"))) and
        (Hits.determineInlinks(index("E"), index) must beEmpty) and
        (Hits.determineInlinks(index("F"), index) must beEqualTo(List("E")))
    }
    "find the Wikipedia outlinks of the HTML" in {
      val outlinks = Hits.findOutlinks(testHtml, Hits.onlyWikipediaUrls)
      (outlinks must contain("https://en.wikipedia.org/wiki/TestThing")) and
        (outlinks must not(contain("https://google.com.au")))
    }
    "strip the head of the HTML" in {
      val stripped = Hits.stripRawHtml(testHtml3)
      (stripped must not(contain("<head>"))) and (stripped must not(contain("</head>"))) and
        (stripped must contain("AIMA book"))
    }
  }

  "The helpers of HITS" should {
    "expand the pages with the pages they link to and from" in {
      (Hits.expandPages(index.filter(_._1 == "F"), index).keySet must beEqualTo(Set("E", "F"))) and
        (Hits.expandPages(index.filter(p => p._1 == "A" || p._1 == "E"), index).keySet must beEqualTo(index.keySet))
    }
    "find the pages that contain all the words of the query" in {
      (Hits.relevantPages("his dad", index, content).keySet must beEqualTo(Set("A", "C", "E"))) and
        (Hits.relevantPages("mom and dad", index, content).keySet must beEqualTo(index.keySet)) and
        (Hits.relevantPages("philosophy", index, content) must beEmpty)
    }
    "normalize the hub scores 1, ..., 6 and the authority scores 6, ..., 1 by the square root of 91" in {
      val normalized = Hits.normalize(index)
      val addresses  = List("A", "B", "C", "D", "E", "F")
      val expected   = (1 to 6).toList.map(i => i.toDouble / math.sqrt(91.0))
      (addresses.map(normalized(_).hub).zip(expected).forall { case (x, y) => math.abs(x - y) < 1e-12 } must beTrue) and
        (addresses.map(normalized(_).authority).zip(expected.reverse).forall { case (x, y) => math.abs(x - y) < 1e-12 } must beTrue)
    }
    "detect the convergence of the scores" in {
      val tiny = index.map { case (a, p) => (a, p.copy(hub = p.hub + 0.0003, authority = p.authority + 0.0004)) }
      val huge = tiny.map { case (a, p) => (a, p.copy(hub = p.hub + 3000000.0, authority = p.authority + 3000000.0)) }
      (Hits.converged(index, index) must beTrue) and (Hits.converged(index, tiny) must beTrue) and
        (Hits.converged(tiny, huge) must beFalse)
    }
  }

  "HITS" should {
    "find D as the best authority and E as the best hub for the query \"inherit\"" in {
      val pages = Hits("inherit", index, content)
      (pages.keySet must beEqualTo(index.keySet)) and
        (pages.values.maxBy(_.authority).address must beEqualTo("D")) and
        (pages.values.maxBy(_.hub).address must beEqualTo("E"))
    }
  }
}
