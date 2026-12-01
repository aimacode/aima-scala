package aima.core.logic.propositional

import org.specs2.mutable.Specification

import scala.util.Random

/** The edge cases of propositional inference: a knowledge base without information or contradictory, a single
  * symbol, a sentence already in conjunctive normal form, no flips for WALKSAT and ties of the branching heuristics.
  *
  * @author Donato Meoli
  */
class PropositionalEdgeCasesSpec extends Specification {
  val A: Symbol = Symbol("A")
  val B: Symbol = Symbol("B")
  val C: Symbol = Symbol("C")

  val noModel: Model = Map.empty

  "TT-ENTAILS" should {
    "entail only the tautologies from a knowledge base without information" in {
      TTEntails(A | !A, B) must beFalse
      TTEntails(A | !A, B | !B) must beTrue
    }
    "entail every sentence from a contradiction" in {
      TTEntails(A & !A, B) must beTrue
    }
  }

  "PL-RESOLUTION" should {
    "prove nothing but tautologies from a knowledge base without information" in {
      PLResolution(A | !A, B) must beFalse
    }
    "prove every sentence from a contradiction" in {
      PLResolution(A & !A, B) must beTrue
    }
    "prove a sentence that is already in the knowledge base" in {
      PLResolution(A & B, A) must beTrue
    }
  }

  "WALKSAT" should {
    "fail with no flips, even on a satisfiable sentence" in {
      WalkSAT(CNF(A), 0.5, 0, new Random(1L)) must beNone
    }
    "make the only symbol of a unit clause true" in {
      WalkSAT(CNF(A), 0.5, 10, new Random(2L)) must_== Some(Map(A -> true))
    }
  }

  "The conversion to conjunctive normal form" should {
    "give the unit clause of a single symbol" in {
      CNF(A) must_== Set(Set(Literal(A)))
    }
    "leave a sentence already in conjunctive normal form as it is" in {
      CNF((A | B) & !C) must_== Set(Set(Literal(A), Literal(B)), Set(Literal(C, positive = false)))
    }
  }

  "The branching heuristics of DPLL" should {
    val symmetric: Set[Clause] =
      Set(Set(Literal(A), Literal(B)), Set(Literal(A, positive = false), Literal(B, positive = false)))
    "leave DPLL with the empty model on the empty set of clauses" in {
      BranchingHeuristics.all.map {
        case (_, h) => DPLLSatisfiable.dpll(Set.empty[Clause], Nil, noModel, h)
      }.distinct must_== List(Some(noModel))
    }
    "choose the only candidate symbol" in {
      BranchingHeuristics.all.map { case (_, h) => h(List(A), Set(Set(Literal(A), Literal(B))))._1 }.distinct must_==
        List(A)
    }
    "break ties in favour of the first candidate, tried with true" in {
      BranchingHeuristics.all.map { case (_, h) => h(List(A, B), symmetric) }.distinct must_== List((A, true))
    }
  }

  "CDCL" should {
    "satisfy the empty set of clauses with the empty model" in {
      CDCLSatisfiable.solve(Set.empty[Clause]) must_== Some(noModel)
    }
  }

  "The restart strategies" should {
    "not restart before any clause has been learnt" in {
      CDCLSatisfiable.lubyWith(1)(0, 1, Nil, 0) must beFalse
      CDCLSatisfiable.glucoseWith(1, 0.7)(0, 1, Nil, 0) must beFalse
      CDCLSatisfiable.noRestart(0, 1, Nil, 0) must beFalse
    }
  }

  "Map coloring as SAT" should {
    "color a single region with the only color" in {
      val clauses = MapColoringSAT.clauses(List("WA"), Nil, List("R"))
      DPLLSatisfiable.solve(clauses).map(MapColoringSAT.coloring(List("WA"), List("R"), _)) must
        beSome(Map("WA" -> "R"))
    }
    "have no clauses and the empty coloring without regions" in {
      val clauses = MapColoringSAT.clauses(Nil, Nil, List("R", "G"))
      (clauses must beEmpty) and
        (DPLLSatisfiable.solve(clauses).map(MapColoringSAT.coloring(Nil, List("R", "G"), _)) must
          beSome(Map.empty[String, String]))
    }
  }

  "A propositional knowledge base" should {
    "entail only the tautologies when it is empty" in {
      PropKB.empty.ask(A) must beFalse
      PropKB.empty.ask(A | !A) must beTrue
    }
    "entail its only sentence and nothing else" in {
      PropKB(A).ask(A) must beTrue
      PropKB(A).ask(B) must beFalse
    }
  }

  "A sentence of a single symbol" should {
    "have that symbol, true in a model where it is true and unknown in the empty model" in {
      A.symbols must_== List(A)
      A.isTrueIn(Map(A -> true)) must beSome(true)
      A.isTrueIn(noModel) must beNone
    }
  }
}
