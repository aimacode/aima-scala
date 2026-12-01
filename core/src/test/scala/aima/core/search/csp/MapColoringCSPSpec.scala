package aima.core.search.csp

import aima.core.search.problems.MapColoring
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class MapColoringCSPSpec extends Specification {
  import BacktrackingSearch._

  val australia: CSP[String, String]         = MapColoring.australia()
  val twoColorAustralia: CSP[String, String] = MapColoring.australia(List("red", "green"))

  "AC-3" should {
    "leave the domains of Australia as they are, since every arc is already consistent" in {
      AC3(australia).map(_.domains) must beSome(australia.domains)
    }
    "delete red from the neighbors of WA once WA is red" in {
      val reduced = AC3(australia.withDomain("WA", List("red")))
      reduced.map(_.domainOf("NT")) must beSome(List("green", "blue"))
      reduced.map(_.domainOf("SA")) must beSome(List("green", "blue"))
      reduced.map(_.domainOf("Q")) must beSome(List("red", "green", "blue"))
    }
    "detect the inconsistency of WA = red and Q = green, which leaves blue to both NT and SA" in {
      AC3(australia.withDomain("WA", List("red")).withDomain("Q", List("green"))) must beNone
    }
  }

  "Backtracking search" should {
    "color Australia" in {
      BacktrackingSearch(australia).map(australia.isSolution) must beSome(true)
    }
    "color Australia with MRV, LCV and forward checking" in {
      BacktrackingSearch(australia, minimumRemainingValues[String, String], leastConstrainingValue[String, String],
        forwardChecking[String, String]).map(australia.isSolution) must beSome(true)
    }
    "color Australia maintaining arc consistency" in {
      BacktrackingSearch(australia, minimumRemainingValues[String, String], domainOrder[String, String],
        maintainingArcConsistency[String, String]).map(australia.isSolution) must beSome(true)
    }
    "fail with two colors" in {
      BacktrackingSearch(twoColorAustralia) must beNone
      BacktrackingSearch(twoColorAustralia, minimumRemainingValues[String, String], domainOrder[String, String],
        maintainingArcConsistency[String, String]) must beNone
    }
  }

  "Min-conflicts" should {
    "color Australia" in {
      MinConflicts(australia, 1000, new Random(1L)).map(australia.isSolution) must beSome(true)
    }
    "fail with two colors" in {
      MinConflicts(twoColorAustralia, 1000, new Random(2L)) must beNone
    }
  }

  "The tree CSP solver" should {
    "color Australia without SA, a tree, with two colors alternating along WA, NT, Q, NSW, V" in {
      val tree     = MapColoring.australiaWithoutSA(List("red", "green"))
      val solution = TreeCSPSolver(tree)
      solution.map(tree.isSolution) must beSome(true)
      solution.map(s => List("WA", "NT", "Q", "NSW", "V").map(s)) must
        beSome(List("red", "green", "red", "green", "red"))
    }
    "order each variable after its parent" in {
      val (order, parent) = TreeCSPSolver.topologicalSort(MapColoring.australiaWithoutSA(List("red")))
      order must beEqualTo(List("WA", "NT", "Q", "NSW", "V", "T"))
      parent must beEqualTo(Map("NT" -> "WA", "Q" -> "NT", "NSW" -> "Q", "V" -> "NSW"))
    }
    "fail with one color" in {
      TreeCSPSolver(MapColoring.australiaWithoutSA(List("red"))) must beNone
    }
  }
}
