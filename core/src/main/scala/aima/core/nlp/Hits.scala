package aima.core.nlp

import scala.annotation.tailrec

/** A web page for HITS: its address, the addresses of the pages that link to it and of those it links to, and its
  * hub and authority scores.
  *
  * @author Donato Meoli
  */
final case class Page(
    address: String,
    inlinks: List[String],
    outlinks: List[String],
    hub: Double = 1.0,
    authority: Double = 1.0
)

/**
  * <pre>
  * function HITS(query) returns pages with hub and authority numbers
  *   pages &larr; EXPAND-PAGES(RELEVANT-PAGES(query))
  *   for each p in pages do
  *     p.AUTHORITY &larr; 1
  *     p.HUB &larr; 1
  *   repeat until convergence do
  *     for each p in pages do
  *       p.AUTHORITY &larr; &sum;<sub>i</sub> INLINK<sub>i</sub>(p).HUB
  *       p.HUB &larr; &sum;<sub>i</sub> OUTLINK<sub>i</sub>(p).AUTHORITY
  *     NORMALIZE(pages)
  *   return pages
  * </pre>
  *
  * Figure 22.1 (3rd edition; not in the 4th edition), following the HITS of aima-python on an index of pages held
  * in memory: the index maps each address to its page, and the content maps each address to the text of the page.
  *
  * Both scores of an iteration are computed from those of the previous one, and only the links between the pages
  * of the expanded set count. The iteration converges when the average change of the hub and of the authority
  * scores is below the threshold, as in the ConvergenceDetector of aima-python, or stops after maxIterations.
  */
object Hits {

  def apply(
      query: String,
      index: Map[String, Page],
      content: Map[String, String],
      threshold: Double = 0.01,
      maxIterations: Int = 1000
  ): Map[String, Page] = {
    val initial = expandPages(relevantPages(query, index, content), index).map {
      case (address, page) => (address, page.copy(hub = 1.0, authority = 1.0))
    }

    @tailrec def loop(pages: Map[String, Page], iteration: Int): Map[String, Page] = {
      val next = normalize(pages.map {
        case (address, page) =>
          val authority = page.inlinks.filter(pages.contains).map(a => pages(a).hub).sum
          val hub       = page.outlinks.filter(pages.contains).map(a => pages(a).authority).sum
          (address, page.copy(hub = hub, authority = authority))
      })
      if (iteration >= maxIterations || converged(pages, next, threshold)) next else loop(next, iteration + 1)
    }

    loop(initial, 1)
  }

  /** The pages of the index whose content contains all the words of the query, ignoring case. */
  def relevantPages(query: String, index: Map[String, Page], content: Map[String, String]): Map[String, Page] = {
    val words = Grammar.tokenize(query).map(_.toLowerCase)
    index.filter {
      case (address, _) =>
        val text = content.getOrElse(address, "").toLowerCase
        words.forall(w => text.contains(w))
    }
  }

  /** The pages, with every page of the index that links to one of them or that one of them links to. */
  def expandPages(pages: Map[String, Page], index: Map[String, Page]): Map[String, Page] = {
    val linked = pages.values.flatMap(p => p.inlinks ++ p.outlinks).filter(a => index.contains(a) && !pages.contains(a))
    pages ++ linked.map(a => (a, index(a)))
  }

  /** The pages with the hub scores divided by the square root of the sum of their squares, and the same for the
    * authority scores.
    */
  def normalize(pages: Map[String, Page]): Map[String, Page] = {
    val hubNorm       = math.sqrt(pages.values.map(p => p.hub * p.hub).sum)
    val authorityNorm = math.sqrt(pages.values.map(p => p.authority * p.authority).sum)
    pages.map {
      case (address, page) =>
        (address, page.copy(hub = divide(page.hub, hubNorm), authority = divide(page.authority, authorityNorm)))
    }
  }

  /** Whether the average absolute change of the hub scores and that of the authority scores from the previous
    * pages to the current ones are both below the threshold.
    */
  def converged(previous: Map[String, Page], current: Map[String, Page], threshold: Double = 0.01): Boolean = {
    def averageChange(score: Page => Double): Double =
      current.toList.map {
        case (address, page) => math.abs(score(page) - previous.get(address).fold(0.0)(score))
      }.sum / current.size.toDouble
    current.isEmpty || (averageChange(_.hub) < threshold && averageChange(_.authority) < threshold)
  }

  /** The addresses of the pages of the index, other than the page, that link to the page. */
  def determineInlinks(page: Page, index: Map[String, Page]): List[String] =
    index.values.filter(p => p.address != page.address && p.outlinks.contains(page.address)).map(_.address).toList.sorted

  /** The targets of the href attributes in the HTML content, transformed by handleUrls. */
  def findOutlinks(content: String, handleUrls: List[String] => List[String] = urls => urls): List[String] =
    handleUrls("""href=['"]?([^'" >]+)""".r.findAllMatchIn(content).map(_.group(1)).toList)

  /** The relative Wikipedia links (/wiki/...) as full URLs, the others dropped. */
  def onlyWikipediaUrls(urls: List[String]): List[String] =
    urls.filter(_.startsWith("/wiki/")).map("https://en.wikipedia.org" + _)

  /** The HTML without its head section. */
  def stripRawHtml(rawHtml: String): String = rawHtml.replaceAll("<head>[\\s\\S]*?</head>", "")

  private def divide(x: Double, norm: Double): Double = if (norm == 0.0) 0.0 else x / norm
}
