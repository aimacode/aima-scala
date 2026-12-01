package aima.core.search.csp

import aima.core.search.problems.NQueens
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class NQueensCSPSpec extends Specification {
  import BacktrackingSearch._

  "AC-3" should {
    "detect that 3 queens cannot be placed" in {
      AC3(NQueens(3)) must beNone
    }
    "delete no row with 8 queens" in {
      AC3(NQueens(8)).map(_.domains) must beSome(NQueens(8).domains)
    }
  }

  "Backtracking search" should {
    "place 8 queens" in {
      val queens = NQueens(8)
      BacktrackingSearch(queens).map(queens.isSolution) must beSome(true)
    }
    "place 8 queens with MRV and forward checking" in {
      val queens = NQueens(8)
      BacktrackingSearch(queens, minimumRemainingValues[Int, Int], domainOrder[Int, Int], forwardChecking[Int, Int])
        .map(queens.isSolution) must beSome(true)
    }
    "fail with 3 queens" in {
      BacktrackingSearch(NQueens(3)) must beNone
    }
  }

  "Min-conflicts" should {
    "place 8 queens" in {
      val queens = NQueens(8)
      MinConflicts(queens, 1000, new Random(1L)).map(queens.isSolution) must beSome(true)
    }
    "fail with 3 queens" in {
      MinConflicts(NQueens(3), 1000, new Random(2L)) must beNone
    }
  }

  "the edge cases" should {
    "place one queen on a board of one square" in {
      val one = NQueens(1)
      BacktrackingSearch(one) must beSome(Map(0 -> 0))
      MinConflicts(one, 1, new Random(1L)) must beSome(Map(0 -> 0))
    }
    "fail for 2 and 3 queens" in {
      BacktrackingSearch(NQueens(2)) must beNone
      BacktrackingSearch(NQueens(3)) must beNone
      MinConflicts(NQueens(3), 100, new Random(1L)) must beNone
    }
  }
}
