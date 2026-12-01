package aima.core.nlp

/**
 * A constituent found by the chart parser: a word with its lexical category, or an edge.
 *
 * @author Donato Meoli
 */
sealed trait Constituent {

  /** The parse tree of the constituent. */
  def tree: Tree = this match {
    case LexicalItem(category, word)   => Phrase(category, List(Word(word)))
    case ChartEdge(_, _, lhs, found, _) => Phrase(lhs, found.map(_.tree))
  }
}

final case class LexicalItem(category: String, word: String) extends Constituent

/** An edge of the chart: the rule lhs &rarr; found expects, with the constituents found spanning the words from
  * start to end (end excluded, positions from 0), and the categories still expected; the edge is complete when it
  * expects nothing.
  */
final case class ChartEdge(start: Int, end: Int, lhs: String, found: List[Constituent], expects: List[String])
    extends Constituent

/** A chart parser in the style of Earley: the chart holds, for each position, the edges that end there. Starting
  * from the edge S_ &rarr; &bull; S, the scanner extends the edges that expect the lexical category of the next
  * word, the predictor adds an empty edge for each rule of a category that an edge expects, and the extender
  * extends the edges that expect the category of a complete edge.
  *
  * Section 23.2 (3rd edition, chart parsers; 23.3 in the 4th edition), following the Chart of aima-python, from
  * the chart parser of the 2nd edition.
  */
object ChartParse {

  /** The edges ending at each position 0, ..., N, in the order they were added. */
  type Chart = Vector[Vector[ChartEdge]]

  /** The complete edges of the start category that span all the words. */
  def parses(grammar: Grammar, words: List[String], start: String = "S"): List[ChartEdge] =
    parse(grammar, words, start)(words.size).toList.filter(e => e.start == 0 && e.lhs == start && e.expects.isEmpty)

  /** The chart of the words. */
  def parse(grammar: Grammar, words: List[String], start: String = "S"): Chart = {
    val empty: Chart = Vector.fill(words.size + 1)(Vector.empty[ChartEdge])
    val initial      = addEdge(grammar, empty, ChartEdge(0, 0, "S_", Nil, List(start)))
    words.zipWithIndex.foldLeft(initial) { case (chart, (word, j)) => scanner(grammar, chart, j, word) }
  }

  /** Adds the edge to the chart, if it is new, and extends or predicts the edges it makes possible. */
  def addEdge(grammar: Grammar, chart: Chart, edge: ChartEdge): Chart =
    if (chart(edge.end).contains(edge)) chart
    else {
      val added = chart.updated(edge.end, chart(edge.end) :+ edge)
      edge.expects match {
        case Nil      => extender(grammar, added, edge)
        case next :: _ => predictor(grammar, added, edge, next)
      }
    }

  /** Extends each edge ending at j that expects a lexical category of the word. */
  def scanner(grammar: Grammar, chart: Chart, j: Int, word: String): Chart =
    chart(j).foldLeft(chart) { (c, edge) =>
      edge.expects match {
        case category :: rest if grammar.isa(word, category) =>
          addEdge(grammar, c, ChartEdge(edge.start, j + 1, edge.lhs, edge.found :+ LexicalItem(category, word), rest))
        case _ => c
      }
    }

  /** Adds an empty edge at the end of the edge for each rule of the category it expects next. */
  def predictor(grammar: Grammar, chart: Chart, edge: ChartEdge, category: String): Chart =
    grammar.rewritesFor(category).foldLeft(chart) { (c, rhs) =>
      addEdge(grammar, c, ChartEdge(edge.end, edge.end, category, Nil, rhs))
    }

  /** Extends each edge ending where the complete edge starts that expects its category. */
  def extender(grammar: Grammar, chart: Chart, edge: ChartEdge): Chart =
    chart(edge.start).foldLeft(chart) { (c, e) =>
      e.expects match {
        case category :: rest if category == edge.lhs =>
          addEdge(grammar, c, ChartEdge(e.start, edge.end, e.lhs, e.found :+ edge, rest))
        case _ => c
      }
    }
}
