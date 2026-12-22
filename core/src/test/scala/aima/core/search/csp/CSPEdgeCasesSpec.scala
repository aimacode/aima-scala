package aima.core.search.csp

import aima.core.search.problems._
import org.specs2.mutable.Specification

import scala.collection.immutable.Queue
import scala.util.Random

/** The edge cases of constraint satisfaction: a single variable, an empty domain, a problem already solved or
  * without solution, no steps for MIN-CONFLICTS, and ties of the ordering heuristics.
  *
  * @author Donato Meoli
  */
class CSPEdgeCasesSpec extends Specification {

  val single: CSP[String, Int] = CSP[String, Int](List("X"), Map("X" -> List(1, 2)), Map.empty[String, List[String]], (_, _, _, _) => true)

  // X and Y must differ, and Y has no value left
  val emptyDomain: CSP[String, Int] =
    CSP[String, Int](List("X", "Y"), Map("X" -> List(1, 2), "Y" -> List.empty[Int]), Map("X" -> List("Y"), "Y" -> List("X")),
      (_, a, _, b) => a != b)

  // two symmetric variables that must differ
  val symmetric: CSP[String, Int] =
    CSP[String, Int](List("X", "Y"), Map("X" -> List(1, 2), "Y" -> List(1, 2)), Map("X" -> List("Y"), "Y" -> List("X")),
      (_, a, _, b) => a != b)

  val inferences: List[BacktrackingSearch.Inference[String, Int]] = List(
    BacktrackingSearch.noInference[String, Int],
    BacktrackingSearch.forwardChecking[String, Int],
    BacktrackingSearch.maintainingArcConsistency[String, Int],
    BacktrackingSearch.maintainingArcConsistencyWith[String, Int]((csp, arcs) =>
      AC3b(csp, arcs, AC3.noArcHeuristic[String, Int])),
    BacktrackingSearch.maintainingArcConsistencyWith[String, Int]((csp, arcs) =>
      AC4(csp, arcs, AC3.noArcHeuristic[String, Int]))
  )

  def backtracking(csp: CSP[String, Int], inference: BacktrackingSearch.Inference[String, Int]): Option[Map[String, Int]] =
    BacktrackingSearch(csp, BacktrackingSearch.firstUnassignedVariable[String, Int],
      BacktrackingSearch.domainOrder[String, Int], inference)

  "Arc consistency and backtracking with inference" should {
    "leave the domain of a single unconstrained variable as it is" in {
      AC3(single).map(_.domains) must beSome(single.domains)
      AC3b(single).map(_.domains) must beSome(single.domains)
      AC4(single).map(_.domains) must beSome(single.domains)
    }
    "fail on an empty domain" in {
      AC3(emptyDomain) must beNone
      AC3b(emptyDomain) must beNone
      AC4(emptyDomain) must beNone
    }
    "assign the first value to a single variable, with every inference" in {
      inferences.map(backtracking(single, _)).distinct must_== List(Some(Map("X" -> 1)))
    }
    "find no solution with an empty domain, with every inference" in {
      inferences.map(backtracking(emptyDomain, _)).distinct must_== List(None)
    }
    "fail on an empty domain with the tree-CSP solver" in {
      TreeCSPSolver(emptyDomain) must beNone
    }
  }

  "Map coloring" should {
    "color a single region with the only color" in {
      BacktrackingSearch(MapColoring(List("T"), Nil, List("red"))) must beSome(Map("T" -> "red"))
    }
  }

  // a grid of easy1 already filled in, and a grid with two 5 in its first row
  val solvedGrid = "483921657967345821251876493548132976729564138136798245372689514814253769695417382"
  val badGrid    = "55" + "." * 79

  "Sudoku" should {
    "return the grid of a Sudoku already solved" in {
      BacktrackingSearch(Sudoku(solvedGrid)).map(a => Sudoku.cells.map(a).mkString) must beSome(solvedGrid)
    }
    "find no solution of a grid with the same digit twice in a row" in {
      AC3(Sudoku(badGrid)) must beNone
      BacktrackingSearch(Sudoku(badGrid)) must beNone
    }
  }

  "MIN-CONFLICTS" should {
    val solved = MapColoring(List("T"), Nil, List("red"))
    "fail with no steps, even when the initial assignment is a solution" in {
      MinConflicts(solved, 0, new Random(1L)) must beNone
    }
    "return the initial assignment when it is already a solution" in {
      MinConflicts(solved, 1, new Random(1L)) must beSome(Map("T" -> "red"))
    }
    "give a variable a value with the fewest conflicts, and every such value on ties" in {
      // X must differ from Y = 1 and Z = 2: 3 has no conflict, 1 and 2 have one each
      val differ = (_: String, a: Int, _: String, b: Int) => a != b
      val csp = CSP[String, Int](
        List("X", "Y", "Z"),
        Map("X" -> List(1, 2, 3), "Y" -> List(1), "Z" -> List(2)),
        Map("X" -> List("Y", "Z"), "Y" -> List("X"), "Z" -> List("X")),
        differ
      )
      val random = new Random(5L)
      MinConflicts.minConflictsValue(csp, "X", Map("Y" -> 1, "Z" -> 2), random) must_== 3
      val tied = List.fill(50)(MinConflicts.minConflictsValue(csp, "X", Map("Y" -> 1, "Z" -> 1), random)).toSet
      tied must_== Set(2, 3)
    }
  }

  "The ordering heuristics" should {
    "select the first variable and keep the order of the domain on ties" in {
      BacktrackingSearch.minimumRemainingValues[String, Int](symmetric, Map.empty) must_== "X"
      BacktrackingSearch.leastConstrainingValue[String, Int](symmetric, "X", Map.empty) must_== List(1, 2)
    }
    "select the only variable and its only value" in {
      val one = CSP[String, Int](List("X"), Map("X" -> List(7)), Map.empty[String, List[String]], (_: String, _: Int, _: String, _: Int) => true)
      BacktrackingSearch.minimumRemainingValues[String, Int](one, Map.empty) must_== "X"
      BacktrackingSearch.leastConstrainingValue[String, Int](one, "X", Map.empty) must_== List(7)
    }
    "keep the arcs in the order given when the domains or the scopes have the same size" in {
      AC3.domJUp[String, Int](symmetric, symmetric.arcs) must_== symmetric.arcs
      val c1 = Constraint.allDiff[String, Int](List("X", "Y"))
      val c2 = Constraint.allDiff[String, Int](List("Y", "Z"))
      ACSolver.satUp[String, Int](List("X" -> c1, "Y" -> c2, "Y" -> c1)) must_== List("X" -> c1, "Y" -> c2, "Y" -> c1)
    }
  }

  val noVariables: NaryCSP[String, Int]   = NaryCSP[String, Int](Nil, Map.empty[String, List[Int]], Nil)
  val oneVariable: NaryCSP[String, Int]   = NaryCSP(List("X" -> List(1, 2, 3)), List(Constraint.isValue[String, Int]("X", 2)))
  val oneValue: NaryCSP[String, Int]      = NaryCSP(List("X" -> List(4)), Nil)
  val noValues: NaryCSP[String, Int]      = NaryCSP(List("X" -> List.empty[Int]), Nil)
  val pigeonhole: NaryCSP[String, Int] =
    NaryCSP(List("X" -> List(1, 2), "Y" -> List(1, 2), "Z" -> List(1, 2)), List(Constraint.allDiff[String, Int](List("X", "Y", "Z"))))

  "N-ary CSPs" should {
    "solve the problem without variables with the empty assignment" in {
      noVariables.isSolution(Map.empty) must beTrue
      ACSearchSolver(noVariables) must beSome(Map.empty[String, Int])
      ACSolver.domainSplitting(noVariables) must beSome(Map.empty[String, Int])
    }
    "solve a single variable by arc consistency and domain splitting" in {
      ACSearchSolver(oneVariable) must beSome(Map("X" -> 2))
      ACSolver.domainSplitting(oneVariable) must beSome(Map("X" -> 2))
    }
    "assign the only value of a single domain" in {
      ACSearchSolver(oneValue) must beSome(Map("X" -> 4))
      ACSolver.domainSplitting(oneValue) must beSome(Map("X" -> 4))
    }
    "fail on an empty domain" in {
      ACSearchSolver(noValues) must beNone
      ACSolver.domainSplitting(noValues) must beNone
    }
    "fail on three variables that must differ with two values" in {
      ACSearchSolver(pigeonhole) must beNone
      ACSolver.domainSplitting(pigeonhole) must beNone
    }
  }

  "The puzzles as n-ary CSPs" should {
    "find no solution of TWO + TWO = FOUR when F cannot be the carry" in {
      val noCarry = Cryptarithmetic.twoTwoFour.copy(domains = Cryptarithmetic.twoTwoFour.domains.updated("F", List(2)))
      ACSearchSolver(noCarry) must beNone
    }
    "fill a crossword of a single word" in {
      ACSearchSolver(Crossword(List("__"), Set("ab"))) must beSome(Map(Crossword.cell(0, 0) -> "a", Crossword.cell(0, 1) -> "b"))
    }
    "find no solution of a crossword whose run has no word of its length" in {
      ACSearchSolver(Crossword(List("__"), Set("abc"))) must beNone
    }
    "fill a Kakuro of a single cell with its clue" in {
      ACSearchSolver(Kakuro(List(List(Clue(None, Some(5)), Blank)))) must beSome(Map(Kakuro.cell(0, 1) -> 5))
    }
    "find no solution of a Kakuro whose two different digits must sum to 1" in {
      ACSearchSolver(Kakuro(List(List(Clue(None, Some(1)), Blank, Blank)))) must beNone
    }
  }

  "AC-3 from a queue of arcs" should {
    "keep a consistent problem when the queue is empty" in {
      AC3(symmetric, Queue.empty[(String, String)]).map(_.domains) must beSome(symmetric.domains)
    }
  }
}
