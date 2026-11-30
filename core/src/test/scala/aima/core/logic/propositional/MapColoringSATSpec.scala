package aima.core.logic.propositional

import aima.core.search.problems.MapColoring
import org.specs2.mutable.Specification

/**
  * Map coloring as SAT (aima-python's MapColoringSAT), solved by DPLL and CDCL.
  *
  * @author Donato Meoli
  */
class MapColoringSATSpec extends Specification {
  import MapColoring.{australiaBorders, australiaRegions}

  val rgb: List[String] = List("R", "G", "B")

  "Map coloring as SAT" should {
    "have, for Australia with 3 colors, 7 at-least-one clauses, 21 at-most-one clauses and 27 border clauses" in {
      MapColoringSAT.australia.size must_== 55
    }
    "be solved by DPLL with a coloring that the CSP of figure 6.1 accepts" in {
      val coloring = DPLLSatisfiable.solve(MapColoringSAT.australia).map(MapColoringSAT.coloring(australiaRegions, rgb, _))
      (coloring.map(_.size), coloring.map(MapColoring.australia(rgb).isSolution)) must_== ((Some(7), Some(true)))
    }
    "be solved by CDCL from the sentence too" in {
      val model = CDCLSatisfiable.satisfyingModel(MapColoringSAT(australiaRegions, australiaBorders, rgb))
      model.map(m => MapColoring.australia(rgb).isSolution(MapColoringSAT.coloring(australiaRegions, rgb, m))) must_==
        Some(true)
    }
    "be unsatisfiable for Australia with 2 colors, since WA, NT and SA border on each other" in {
      DPLLSatisfiable.solve(MapColoringSAT.clauses(australiaRegions, australiaBorders, List("R", "G"))) must_== None
    }
    "give the color of each region of a model" in {
      val model: Model = Map(
        MapColoringSAT.symbol("A", "R") -> true,
        MapColoringSAT.symbol("A", "G") -> false,
        MapColoringSAT.symbol("B", "R") -> false,
        MapColoringSAT.symbol("B", "G") -> true
      )
      MapColoringSAT.coloring(List("A", "B"), List("R", "G"), model) must_== Map("A" -> "R", "B" -> "G")
    }
  }
}
