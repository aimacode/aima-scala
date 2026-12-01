package aima.core.search.csp

import aima.core.search.problems.{Crossword, Cryptarithmetic, Kakuro}
import org.specs2.mutable.Specification

/**
 * The tests of NaryCSP, ACSolver, ACSearchSolver, Crossword and Kakuro in aima-python's tests/test_csp.py.
 *
 * @author Donato Meoli
 */
class NaryCSPSpec extends Specification {
  import ACSolver._

  type Solver[Var, Value] = NaryCSP[Var, Value] => Option[Map[Var, Value]]

  def solvers[Var, Value]: List[(String, Solver[Var, Value])] = List(
    ("domain splitting", (csp: NaryCSP[Var, Value]) => domainSplitting(csp)),
    ("domain splitting without heuristic", (csp: NaryCSP[Var, Value]) => domainSplitting(csp, noHeuristic[Var, Value])),
    ("the search solver", (csp: NaryCSP[Var, Value]) => ACSearchSolver(csp)),
    ("the search solver without heuristic", (csp: NaryCSP[Var, Value]) => ACSearchSolver(csp, noHeuristic[Var, Value]))
  )

  val crosswordSolutions: List[Map[String, String]] = List(
    Map(
      "one_across"   -> "has",
      "one_down"     -> "hold",
      "two_down"     -> "syntax",
      "three_across" -> "land",
      "four_across"  -> "ant"
    ),
    Map(
      "one_across"   -> "bus",
      "one_down"     -> "buys",
      "two_down"     -> "search",
      "three_across" -> "year",
      "four_across"  -> "car"
    )
  )

  "An n-ary CSP" should {
    val csp =
      NaryCSP(List("a" -> List(1, 2, 3), "b" -> List(1, 2, 3)), List(Constraint.allDiff[String, Int](List("a", "b"))))
    "have the variables in the order of the domains" in {
      csp.variables must beEqualTo(List("a", "b"))
    }
    "tell the consistent assignments" in {
      csp.isConsistent(Map("a" -> 1, "b" -> 2)) must beTrue
      csp.isConsistent(Map("a" -> 1, "b" -> 1)) must beFalse
      csp.isConsistent(Map("a" -> 1)) must beTrue
      csp.isSolution(Map("a" -> 1)) must beFalse
    }
    "link each variable to the constraints on it" in {
      csp.constraintsOf.map { case (v, cs) => v -> cs.size } must beEqualTo(Map("a" -> 1, "b" -> 1))
    }
  }

  "GAC" should {
    "prune the values without support" in {
      val csp = NaryCSP(
        List("x" -> List(1, 2, 3), "y" -> List(1, 2, 3), "z" -> List(1, 2, 3)),
        List(Constraint.sum(List("x", "y", "z"), 8), Constraint.isValue("x", 3))
      )
      gac(csp) must beSome(Map("x" -> List(3), "y" -> List(2, 3), "z" -> List(2, 3)))
    }
    "detect an inconsistency" in {
      val csp = NaryCSP(List("x" -> List(1, 2), "y" -> List(1, 2)), List(Constraint.sum(List("x", "y"), 5)))
      gac(csp) must beNone
    }
    "order the arcs with sat_up from the smallest scope" in {
      val unary  = Constraint.isValue[String, Int]("x", 1)
      val binary = Constraint.allDiff[String, Int](List("x", "y"))
      satUp[String, Int](List(("x", binary), ("y", binary), ("x", unary))) must beEqualTo(
        List(("x", unary), ("x", binary), ("y", binary))
      )
    }
    "split a domain in two halves" in {
      partitionDomain(List(1, 2, 3, 4, 5)) must beEqualTo((List(1, 2), List(3, 4, 5)))
    }
  }

  solvers[String, String].foreach {
    case (name, solve) =>
      s"Arc consistency with $name" should {
        "solve the crossword of words" in {
          solve(Crossword.wordCrossword).map(solution => crosswordSolutions.contains(solution)) must beSome(true)
        }
        "solve the crossword of letters" in {
          val crossword = Crossword(Crossword.crossword1, Crossword.words1)
          solve(crossword).map(crossword.isSolution) must beSome(true)
        }
      }
  }

  solvers[String, Int].foreach {
    case (name, solve) =>
      s"Arc consistency with $name" should {
        "solve TWO + TWO = FOUR" in {
          val solution = solve(Cryptarithmetic.twoTwoFour)
          solution.map(Cryptarithmetic.twoTwoFour.isSolution) must beSome(true)
          solution.map { s =>
            val two = 100 * s("T") + 10 * s("W") + s("O")
            two + two == 1000 * s("F") + 100 * s("O") + 10 * s("U") + s("R")
          } must beSome(true)
        }
        "solve SEND + MORE = MONEY" in {
          solve(Cryptarithmetic.sendMoreMoney) must beSome(
            Map(
              "S"  -> 9,
              "M"  -> 1,
              "E"  -> 5,
              "N"  -> 6,
              "D"  -> 7,
              "O"  -> 0,
              "R"  -> 8,
              "Y"  -> 2,
              "C1" -> 1,
              "C2" -> 1,
              "C3" -> 0,
              "C4" -> 1
            )
          )
        }
        "solve the Kakuro puzzles" in {
          List(Kakuro.kakuro1, Kakuro.kakuro2, Kakuro.kakuro3).map { puzzle =>
            val kakuro = Kakuro(puzzle)
            solve(kakuro).map(kakuro.isSolution)
          } must beEqualTo(List.fill(3)(Some(true)))
        }
      }
  }

  "A crossword" should {
    "have distinct variables on a large grid" in {
      val crossword = Crossword(List.fill(12)("_" * 12), Set("a" * 12))
      crossword.variables.distinct.size must beEqualTo(144)
      Crossword.cell(1, 11) must not(beEqualTo(Crossword.cell(11, 1)))
    }
  }

  "A Kakuro puzzle" should {
    "have the blank cells as variables and a sum and an all-different constraint per run" in {
      val kakuro = Kakuro(Kakuro.kakuro2)
      kakuro.variables must beEqualTo(List("X0101", "X0102", "X0201", "X0202", "X0203", "X0301", "X0302", "X0303"))
      kakuro.constraints.size must beEqualTo(12)
    }
  }

  "GAC with domain splitting" should {
    val twoColors = List(1, 2)
    "split a domain that GAC leaves with two values, and find a solution" in {
      val csp = NaryCSP(List("x" -> twoColors, "y" -> twoColors), List(Constraint.allDiff[String, Int](List("x", "y"))))
      (ACSolver.gac(csp) must_== Some(Map("x" -> twoColors, "y" -> twoColors))) and
        (ACSolver.domainSplitting(csp) must_== Some(Map("x" -> 1, "y" -> 2)))
    }
    "find no solution for a triangle with two colors, where GAC alone prunes nothing" in {
      val triangle = NaryCSP(
        List("x" -> twoColors, "y" -> twoColors, "z" -> twoColors),
        List(
          Constraint.allDiff[String, Int](List("x", "y")),
          Constraint.allDiff[String, Int](List("y", "z")),
          Constraint.allDiff[String, Int](List("x", "z"))
        )
      )
      (ACSolver.gac(triangle).map(_.values.map(_.size).toList) must_== Some(List(2, 2, 2))) and
        (ACSolver.domainSplitting(triangle) must_== None) and
        (ACSolver.domainSplitting(triangle, ACSolver.noHeuristic[String, Int]) must_== None)
    }
  }
}
