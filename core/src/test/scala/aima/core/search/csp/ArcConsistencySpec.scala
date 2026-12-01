package aima.core.search.csp

import aima.core.search.problems.{NQueens, Sudoku, Zebra}
import org.specs2.mutable.Specification

import scala.collection.immutable.Queue

/**
 * The tests of AC3, AC3b and AC4 in aima-python's tests/test_csp.py, and the Sudoku and Zebra puzzles.
 *
 * @author Donato Meoli
 */
class ArcConsistencySpec extends Specification {
  import BacktrackingSearch._

  type Propagation = CSP[String, Int] => Option[CSP[String, Int]]

  def twoVariables(a: List[Int], b: List[Int], constraint: (String, Int, String, Int) => Boolean): CSP[String, Int] =
    CSP[String, Int](List("A", "B"), Map("A" -> a, "B" -> b), Map("A" -> List("B"), "B" -> List("A")), constraint)

  def algorithm(name: String, propagation: Propagation): (String, Propagation) = (name, propagation)

  val algorithms: List[(String, Propagation)] = List(
    algorithm("AC-3", csp => AC3(csp)),
    algorithm("AC-3 with dom_j_up", csp => AC3(csp, Queue.from(csp.arcs), AC3.domJUp[String, Int])),
    algorithm("AC-3b", csp => AC3b(csp)),
    algorithm("AC-3b with dom_j_up", csp => AC3b(csp, csp.arcs, AC3.domJUp[String, Int])),
    algorithm("AC-4", csp => AC4(csp)),
    algorithm("AC-4 with dom_j_up", csp => AC4(csp, csp.arcs, AC3.domJUp[String, Int]))
  )

  val digits: List[Int] = List(0, 1, 2, 3, 4)

  algorithms.foreach {
    case (name, propagation) =>
      name should {
        "detect that x even, x + y = 4 and y odd cannot hold" in {
          propagation(twoVariables(digits, digits, (_, x, _, y) => x % 2 == 0 && x + y == 4 && y % 2 != 0)) must beNone
        }
        "delete 1 and 3 from both domains when x is even and x + y = 4" in {
          propagation(twoVariables(digits, digits, (_, x, _, y) => x % 2 == 0 && x + y == 4))
            .map(_.domains) must beSome(Map("A" -> List(0, 2, 4), "B" -> List(0, 2, 4)))
        }
        "keep the domains that are already arc consistent" in {
          val constraint: (String, Int, String, Int) => Boolean =
            (xv, x, yv, y) => (xv == "A" && yv == "B") || (xv == "B" && yv == "A" && x > y)
          propagation(twoVariables(List(2, 4), List(3, 5), constraint))
            .map(_.domains) must beSome(Map("A" -> List(2, 4), "B" -> List(3, 5)))
        }
      }
  }

  "AC-3, AC-3b and AC-4" should {
    "solve the easy Sudoku by themselves, with the same domains" in {
      val easy    = Sudoku(Sudoku.easy1)
      val reduced = List(AC3(easy), AC3b(easy), AC4(easy))
      reduced.map(_.map(_.domains.values.forall(_.size == 1))) must beEqualTo(List.fill(3)(Some(true)))
      reduced.distinct.size must beEqualTo(1)
      reduced.head.map(csp => easy.isSolution(csp.domains.map { case (v, d) => v -> d.head })) must beSome(true)
    }
    "reduce the harder Sudoku to the same domains" in {
      val harder  = Sudoku(Sudoku.harder1)
      val reduced = List(AC3(harder), AC3b(harder), AC4(harder)).map(_.map(_.domains))
      reduced.head must beSome
      reduced.distinct.size must beEqualTo(1)
    }
  }

  "Backtracking search" should {
    "place 8 queens maintaining arc consistency with AC-3b and with AC-4" in {
      val queens = NQueens(8)
      val withAC3b = maintainingArcConsistencyWith[Int, Int]((csp, arcs) => AC3b(csp, arcs, AC3.domJUp[Int, Int]))
      val withAC4  = maintainingArcConsistencyWith[Int, Int]((csp, arcs) => AC4(csp, arcs, AC3.domJUp[Int, Int]))
      List(withAC3b, withAC4).map { inference =>
        BacktrackingSearch(queens, minimumRemainingValues[Int, Int], domainOrder[Int, Int], inference)
          .map(queens.isSolution)
      } must beEqualTo(List(Some(true), Some(true)))
    }
    "solve the Sudokus with MRV and forward checking" in {
      List(Sudoku.easy1, Sudoku.harder1).map { grid =>
        val sudoku = Sudoku(grid)
        BacktrackingSearch(sudoku, minimumRemainingValues[Int, Int], domainOrder[Int, Int], forwardChecking[Int, Int])
          .map(sudoku.isSolution)
      } must beEqualTo(List(Some(true), Some(true)))
    }
    "solve the Zebra puzzle" in {
      val zebra = Zebra()
      BacktrackingSearch(zebra, minimumRemainingValues[String, Int], domainOrder[String, Int],
        forwardChecking[String, Int]) must beSome(
        Map(
          "Red" -> 3, "Yellow" -> 1, "Blue" -> 2, "Green" -> 5, "Ivory" -> 4, "Dog" -> 4, "Fox" -> 1, "Snails" -> 3,
          "Horse" -> 2, "Zebra" -> 5, "OJ" -> 4, "Tea" -> 2, "Coffee" -> 5, "Milk" -> 3, "Water" -> 1,
          "Englishman" -> 3, "Spaniard" -> 4, "Norwegian" -> 1, "Ukrainian" -> 2, "Japanese" -> 5, "Kools" -> 1,
          "Chesterfields" -> 2, "Winston" -> 3, "LuckyStrike" -> 4, "Parliaments" -> 5
        )
      )
    }
  }

  "The arc heuristics" should {
    val csp = CSP[String, Int](
      List("A", "B", "C"),
      Map("A" -> List(1, 2, 3), "B" -> List(1), "C" -> List(1, 2)),
      Map("A" -> List("B", "C"), "B" -> List("A"), "C" -> List("A")),
      (_, a, _, b) => a != b
    )
    val arcs = List(("B", "A"), ("A", "C"), ("A", "B"))
    "leave the arcs in their order without heuristic (no_arc_heuristic)" in {
      AC3.noArcHeuristic[String, Int](csp, arcs) must_== arcs
    }
    "pop first the arcs (Xi, Xj) with the smallest domain of Xj (dom_j_up)" in {
      AC3.domJUp[String, Int](csp, arcs) must_== List(("A", "B"), ("A", "C"), ("B", "A"))
    }
    "lead AC-3 to the same domains" in {
      AC3(csp, Queue.from(csp.arcs), AC3.domJUp[String, Int]).map(_.domains) must_==
        AC3(csp, Queue.from(csp.arcs), AC3.noArcHeuristic[String, Int]).map(_.domains)
    }
  }
}
