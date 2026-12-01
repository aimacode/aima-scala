package aima.core.nlp

import scala.annotation.tailrec
import scala.collection.mutable

/** Parsing as search (section 23.2.1 of the 4th edition), after `TextParsingProblem`, `astar_search_parsing` and
  * `beam_search_parsing` of aima-python: a bottom-up search whose states are sequences of words and categories,
  * from the words of the sentence to the single category S. As long as a word of the state has lexical categories,
  * the successors replace one such word by one of its categories; afterwards they replace a span of the state that
  * is the right-hand side of a rule by the category on its left. The cost of a state is its length, and the
  * heuristic is its length again, since every reduction shortens the state by at most its length minus one.
  *
  * @author Donato Meoli
  */
object ParsingAsSearch {

  /** The successors of the state: its lexical rewritings while some word has a category, else its reductions. */
  def successors(grammar: Grammar, state: List[String]): List[List[String]] = {
    val lexical = state.indices.toList.flatMap { i =>
      grammar.categories.getOrElse(state(i), Nil).map(category => state.updated(i, category))
    }
    if (lexical.nonEmpty) lexical
    else {
      val byRightHandSide = grammar.rules.toList.flatMap {
        case (lhs, alternatives) => alternatives.map(rhs => (rhs, lhs))
      }.groupMap(_._1)(_._2)
      for {
        start <- state.indices.toList
        end   <- (start + 1 to state.size).toList
        lhs   <- byRightHandSide.getOrElse(state.slice(start, end), Nil)
      } yield state.take(start) ++ (lhs :: state.drop(end))
    }
  }

  private def key(state: List[String]): (Int, String) = (state.size, state.mkString(" "))

  /** Whether A* search, with f = cost + heuristic = 2 &times; the length of the state, reduces the words to the
    * goal category; the states already reached are not expanded again.
    */
  def astarSearchParsing(words: List[String], grammar: Grammar, goal: String = "S"): Boolean = {
    val frontier = mutable.PriorityQueue(words)(Ordering.by[List[String], (Int, String)](key).reverse)
    val reached  = mutable.Set(words)

    @tailrec def loop(): Boolean =
      if (frontier.isEmpty) false
      else {
        val state = frontier.dequeue()
        if (state == List(goal)) true
        else {
          successors(grammar, state).filterNot(reached.contains).foreach { next =>
            reached += next
            frontier.enqueue(next)
          }
          loop()
        }
      }

    loop()
  }

  /** Whether beam search reduces the words to the goal category: at each level all the states of the beam are
    * expanded and the b best successors (the shortest ones, then in alphabetical order) form the next beam.
    */
  def beamSearchParsing(words: List[String], grammar: Grammar, b: Int = 3, goal: String = "S"): Boolean = {
    @tailrec def loop(beam: List[List[String]]): Boolean =
      if (beam.isEmpty) false
      else if (beam.contains(List(goal))) true
      else
        loop(beam.flatMap(state => successors(grammar, state).filterNot(_ == state)).distinct.sortBy(key).take(b))

    loop(List(words))
  }
}
