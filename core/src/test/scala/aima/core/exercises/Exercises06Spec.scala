package aima.core.exercises

import aima.core.search.csp.BacktrackingSearch._
import aima.core.search.csp.{AC3, AC3b, AC4, ACSearchSolver, ACSolver, BacktrackingSearch, CSP, MinConflicts}
import aima.core.search.problems.{Cryptarithmetic, MapColoring, Sudoku, Zebra}
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * Tests of the exercises of chapter 6 (Constraint Satisfaction Problems) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises06Spec extends Specification {

  val colors: List[String] = List("red", "green", "blue", "yellow")

  /** All the complete assignments of the variables, by brute force. */
  def assignments[V, D](csp: CSP[V, D]): List[Map[V, D]] =
    csp.variables.foldLeft(List(Map.empty[V, D])) { (partial, variable) =>
      for { assignment <- partial; value <- csp.domainOf(variable) } yield assignment.updated(variable, value)
    }

  // 6-Constraint-Satisfaction-Problems/ex_1
  "ch06_ex1: Australia has colorings with 3 and 4 colors, none with 2, and backtracking fails only with 2" in {
    val counts = List(2, 3, 4).map { k =>
      val csp = MapColoring.australia(colors.take(k))
      (assignments(csp).count(csp.isSolution), BacktrackingSearch(csp).isDefined)
    }
    counts.map(_._1 > 0) must beEqualTo(List(false, true, true))
    counts.map(_._2) must beEqualTo(List(false, true, true))
    // 6 colorings of the mainland with 3 colors, times 3 colors of Tasmania
    counts(1)._1 must beEqualTo(18)
  }

  // 6-Constraint-Satisfaction-Problems/ex_5
  "ch06_ex5: TWO + TWO = FOUR is solved with distinct digits that satisfy the sum" in {
    val solvers = List(ACSolver.domainSplitting(Cryptarithmetic.twoTwoFour), ACSearchSolver(Cryptarithmetic.twoTwoFour))
    solvers.forall {
      case Some(s) =>
        val letters = List("T", "W", "O", "F", "U", "R").map(s)
        val two     = 100 * s("T") + 10 * s("W") + s("O")
        val four    = 1000 * s("F") + 100 * s("O") + 10 * s("U") + s("R")
        letters.distinct.size == 6 && two + two == four && s("T") != 0 && s("F") != 0
      case None => false
    } must beTrue
  }

  // 6-Constraint-Satisfaction-Problems/ex_7
  "ch06_ex7: the Zebra puzzle has one solution: excluding any of its values leaves none" in {
    val zebra = Zebra()
    def solve(csp: CSP[String, Int]): Option[Map[String, Int]] =
      BacktrackingSearch(csp, minimumRemainingValues[String, Int], domainOrder[String, Int], forwardChecking[String, Int])
    val solution = solve(zebra)
    solution.exists(zebra.isSolution) must beTrue
    solution.toList.flatten.forall {
      case (variable, value) => solve(zebra.withDomain(variable, zebra.domainOf(variable).filterNot(_ == value))).isEmpty
    } must beTrue
  }

  // 6-Constraint-Satisfaction-Problems/ex_11
  "ch06_ex11: AC-3 detects that WA = green and V = red cannot be extended" in {
    val csp = MapColoring.australia().withDomain("WA", List("green")).withDomain("V", List("red"))
    AC3(csp) must beNone
  }

  // 6-Constraint-Satisfaction-Problems/ex_12
  "ch06_ex12: AC-3 detects that WA = red and V = blue cannot be extended" in {
    val csp = MapColoring.australia().withDomain("WA", List("red")).withDomain("V", List("blue"))
    AC3(csp) must beNone
    // while WA = red and V = red can
    AC3(MapColoring.australia().withDomain("WA", List("red")).withDomain("V", List("red"))) must beSome
  }

  // 6-Constraint-Satisfaction-Problems/ex_14
  "ch06_ex14: AC-4 prunes the same domains as AC-3 and AC-3b on random binary CSPs" in {
    val random = new Random(14L)
    val variables = List("A", "B", "C", "D", "E")
    List.fill(30) {
      val pairs = variables.zipWithIndex
        .flatMap { case (x, i) => variables.drop(i + 1).map(y => (x, y)) }
        .filter(_ => random.nextDouble() < 0.6)
      val allowed = pairs.map { pair =>
        pair -> (for { a <- 0 to 3; b <- 0 to 3 } yield (a, b)).filter(_ => random.nextDouble() < 0.5).toSet
      }.toMap
      val csp = CSP[String, Int](
        variables,
        variables.map(v => v -> (0 to 3).toList).toMap,
        variables.map(v => v -> pairs.collect { case (`v`, y) => y; case (x, `v`) => x }).toMap,
        (x, a, y, b) =>
          allowed.get((x, y)).map(_.contains((a, b))).orElse(allowed.get((y, x)).map(_.contains((b, a)))).getOrElse(true)
      )
      val ac3 = AC3(csp).map(_.domains)
      ac3 == AC3b(csp).map(_.domains) && ac3 == AC4(csp).map(_.domains)
    }.forall(identity) must beTrue
  }

  // 6-Constraint-Satisfaction-Problems/ex_16
  "ch06_ex16: min-conflicts on the easy Sudoku keeps the given cells and returns no conflicts if it succeeds" in {
    val sudoku = Sudoku(Sudoku.easy1)
    val given = Sudoku.easy1.toList.filter(c => c == '.' || c.isDigit).zipWithIndex.collect {
      case (c, cell) if c.isDigit => cell -> c.asDigit
    }
    MinConflicts(sudoku, 2000, new Random(16L)).forall { assignment =>
      sudoku.isSolution(assignment) && given.forall { case (cell, digit) => assignment(cell) == digit }
    } must beTrue
  }
}
