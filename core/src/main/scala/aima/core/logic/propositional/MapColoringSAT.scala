package aima.core.logic.propositional

import aima.core.search.problems.MapColoring

/**
  * Map coloring as a satisfiability problem, as aima-python's MapColoringSAT: the symbol R_c says that region R has
  * color c, and the clauses say that each region has at least one color and at most one, and that two bordering
  * regions do not have the same color. A model of the clauses is a coloring of the map (section 7.6, where SAT
  * solvers are applied to CSPs such as this one of section 6.1).
  *
  * @author Donato Meoli
  */
object MapColoringSAT {

  /** The symbol R_c: region R has color c. */
  def symbol(region: String, color: String): Symbol = Symbol(s"${region}_$color")

  /** The clauses of the problem. */
  def clauses(regions: List[String], borders: List[(String, String)], colors: List[String]): Set[Clause] = {
    val atLeastOne = regions.map(r => colors.map(c => Literal(symbol(r, c))).toSet)
    val atMostOne = for {
      r       <- regions
      (c1, i) <- colors.zipWithIndex
      c2      <- colors.drop(i + 1)
    } yield Set(Literal(symbol(r, c1), positive = false), Literal(symbol(r, c2), positive = false))
    val different = for {
      (r1, r2) <- borders
      c        <- colors
    } yield Set(Literal(symbol(r1, c), positive = false), Literal(symbol(r2, c), positive = false))
    (atLeastOne ++ atMostOne ++ different).toSet
  }

  /** The problem as a sentence: the conjunction of its clauses. */
  def apply(regions: List[String], borders: List[(String, String)], colors: List[String]): Sentence =
    Sentence.conjunction(clauses(regions, borders, colors).toList.map { clause =>
      Sentence.disjunction(clause.toList.map(l => if (l.positive) (l.symbol: Sentence) else Not(l.symbol)))
    })

  /** The coloring of a model: the color of each region whose symbol is true for exactly one color. */
  def coloring(regions: List[String], colors: List[String], model: Model): Map[String, String] =
    regions.flatMap { r =>
      colors.filter(c => model.get(symbol(r, c)).contains(true)) match {
        case List(c) => List(r -> c)
        case _       => Nil
      }
    }.toMap

  /** The map of Australia (figure 6.1) with the colors R, G and B (aima-python's australia_sat). */
  val australia: Set[Clause] = clauses(MapColoring.australiaRegions, MapColoring.australiaBorders, List("R", "G", "B"))
}
