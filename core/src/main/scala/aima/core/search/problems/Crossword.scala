package aima.core.search.problems

import aima.core.search.csp.{Constraint, NaryCSP}

/** Crossword puzzles as n-ary CSPs.
  *
  * From aima-python's csp.py (Crossword, csp_crossword), after Poole and Mackworth, Artificial Intelligence:
  * Foundations of Computational Agents (2nd edition, 2017), exercise 4.3. A puzzle is a grid of rows, with '_' for a
  * cell to fill and '*' for a blocked one; each cell is a variable whose domain is the letters, and each maximal run
  * of two or more cells, across or down, must spell one of the words.
  *
  * @author Donato Meoli
  */
object Crossword {

  /** The name of the variable of the cell in the row and column (distinct also when the grid has ten or more rows
    * or columns).
    */
  def cell(row: Int, col: Int): String = s"p${col}_$row"

  val letters: List[String] = ('a' to 'z').toList.map(_.toString)

  def apply(puzzle: List[String], words: Set[String]): NaryCSP[String, String] = {
    def runs(line: List[(Char, String)]): List[List[String]] =
      line
        .foldRight(List(List.empty[String])) {
          case (('_', variable), run :: done) => (variable :: run) :: done
          case (_, done)                      => Nil :: done
        }
        .filter(_.size > 1)

    val rows    = puzzle.map(_.toList)
    val indexed = rows.zipWithIndex.map { case (line, i) => line.zipWithIndex.map { case (c, j) => (c, cell(i, j)) } }
    val columns = indexed.transpose
    val variables = for {
      line          <- indexed
      ('_', variable) <- line
    } yield variable
    val constraints = (indexed ++ columns).flatMap(runs).map(scope => Constraint.isWord[String](scope, words))
    NaryCSP(variables, variables.map(v => v -> letters).toMap, constraints)
  }

  /** The crossword of aima-python's csp.py (csp_crossword), with words as variables: the domain of each variable
    * is the words of its length, and two words that cross meet at the same letter.
    */
  val wordCrossword: NaryCSP[String, String] = NaryCSP(
    List(
      "one_across"   -> List("ant", "big", "bus", "car", "has"),
      "one_down"     -> List("book", "buys", "hold", "lane", "year"),
      "two_down"     -> List("ginger", "search", "symbol", "syntax"),
      "three_across" -> List("book", "buys", "hold", "land", "year"),
      "four_across"  -> List("ant", "big", "bus", "car", "has")
    ),
    List(
      Constraint.meetAt("one_across", "one_down", 0, 0),
      Constraint.meetAt("one_across", "two_down", 2, 0),
      Constraint.meetAt("three_across", "two_down", 2, 2),
      Constraint.meetAt("three_across", "one_down", 0, 2),
      Constraint.meetAt("four_across", "two_down", 0, 4)
    )
  )

  /** The grid of aima-python's csp.py (crossword1). */
  val crossword1: List[String] = List(
    "___**",
    "_*_**",
    "____*",
    "_*_**",
    "**___",
    "**_**"
  )

  /** The words of aima-python's csp.py (words1). */
  val words1: Set[String] = Set(
    "ant", "big", "bus", "car", "has", "book", "buys", "hold", "lane", "year", "ginger", "search", "symbol", "syntax"
  )
}
