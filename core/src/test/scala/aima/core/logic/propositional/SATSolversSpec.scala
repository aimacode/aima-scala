package aima.core.logic.propositional

import org.specs2.mutable.Specification

/**
  * DPLL with the branching heuristics and CDCL with the restart strategies, on the instances of aima-python's
  * test_logic.py and on the pigeonhole problem with 3 pigeons and 2 holes, which is unsatisfiable.
  *
  * @author Donato Meoli
  */
class SATSolversSpec extends Specification {
  import BranchingHeuristics.{BranchingHeuristic, dlcs, dlis, jw, jw2, moms, momsf, noBranchingHeuristic, posit, zm}
  import CDCLSatisfiable.{glucose, glucoseWith, luby, lubySequence, lubyWith, noRestart}

  val heuristics: List[(String, BranchingHeuristic)] = BranchingHeuristics.all

  val A: Symbol = Symbol("A")
  val B: Symbol = Symbol("B")
  val C: Symbol = Symbol("C")
  val D: Symbol = Symbol("D")
  val E: Symbol = Symbol("E")
  val F: Symbol = Symbol("F")
  val P: Symbol = Symbol("P")

  val forced: Sentence = Sentence.conjunction(
    List(A, !B, C, A | !D, !E | !D, C | !D, !A | !F, E | !F, !D | !F, B | !C | D, A | !E | F, !A | E | D)
  )
  val forcedModel: Model = Map(A -> true, B -> false, C -> true, D -> true, E -> false, F -> false)

  val sat: Sentence  = Sentence.conjunction(List(A | B | C, !A | !B, !B | !C, A | C))
  val sat2: Sentence = Sentence.conjunction(List(A | B | C, !A | !B, !B | !C, A | C, D | !A, !D | B))
  val contradiction: Sentence = P & !P

  /** Pigeon i in hole j, for 3 pigeons and 2 holes: each pigeon in a hole, and no two pigeons in the same hole. */
  def pigeon(i: Int, j: Int): Symbol = Symbol(s"P$i$j")
  val pigeonhole: Sentence = Sentence.conjunction(
    (1 to 3).toList.map(i => pigeon(i, 1) | pigeon(i, 2)) ++
      (for {
        j <- 1 to 2
        i <- 1 to 3
        k <- (i + 1) to 3
      } yield !pigeon(i, j) | !pigeon(k, j)).toList
  )

  def satisfies(s: Sentence, model: Option[Model]): Boolean = model.exists(m => Sentence.plTrue(s, m).contains(true))

  "DPLL" should {
    "find the models of the instances of test_logic.py" in {
      DPLLSatisfiable.satisfyingModel(forced) must_== Some(forcedModel)
      DPLLSatisfiable.satisfyingModel(A & B & !C & D) must_== Some(Map(A -> true, B -> true, C -> false, D -> true))
      DPLLSatisfiable.satisfyingModel(A <=> B) must_== Some(Map(A -> true, B -> true))
      DPLLSatisfiable.satisfyingModel(A & !B) must_== Some(Map(A -> true, B -> false))
      DPLLSatisfiable.satisfyingModel(contradiction) must beNone
    }
    "find a model, or none, with every branching heuristic" in {
      heuristics.map { case (name, h) => name -> satisfies(sat, DPLLSatisfiable.satisfyingModel(sat, h)) } must_==
        heuristics.map { case (name, _) => name -> true }
      heuristics.map { case (name, h) => name -> DPLLSatisfiable.satisfyingModel(contradiction, h).isDefined } must_==
        heuristics.map { case (name, _) => name -> false }
      heuristics.map { case (name, h) => name -> DPLLSatisfiable.satisfyingModel(pigeonhole, h).isDefined } must_==
        heuristics.map { case (name, _) => name -> false }
    }
  }

  "the branching heuristics" should {
    val clauses = CNF(Sentence.conjunction(List(A | B, !A | C, !B | !C | D, !A | !D)))
    "choose by the occurrences in the clauses of minimum size" in {
      moms(List(A, B, C, D), clauses) must_== ((A, true))
      momsf(0)(List(A, B, C, D), clauses) must_== ((A, false))
      posit(List(A, B, C, D), clauses) must_== ((A, false))
      zm(List(A, B, C, D), clauses) must_== ((A, true))
    }
    "choose by the occurrences in all the clauses" in {
      dlis(List(A, B, C, D), clauses) must_== ((A, false))
      dlcs(List(A, B, C, D), clauses) must_== ((A, false))
      jw(List(A, B, C, D), clauses) must_== ((A, true))
      jw2(List(A, B, C, D), clauses) must_== ((A, false))
      noBranchingHeuristic(List(D, A), clauses) must_== ((D, true))
    }
  }

  "CDCL" should {
    "find the models of the instances of test_logic.py" in {
      CDCLSatisfiable.satisfyingModel(forced) must_== Some(forcedModel)
      CDCLSatisfiable.satisfyingModel(A & B & !C & D) must_== Some(Map(A -> true, B -> true, C -> false, D -> true))
      CDCLSatisfiable.satisfyingModel(A <=> B) must_== Some(Map(A -> true, B -> true))
      CDCLSatisfiable.satisfyingModel(A & !B) must_== Some(Map(A -> true, B -> false))
      CDCLSatisfiable.satisfyingModel(contradiction) must beNone
    }
    "handle repeated literals and tautologies (test_cdcl_repeated_literals_and_tautologies of aima-python)" in {
      // a clause is a set of literals, so a repeated literal cannot take both watches of its clause, and the
      // tautologies, which would watch the two literals of one symbol, are dropped
      val aab: Clause = Set(Literal(A), Literal(A), Literal(B))
      (aab.size must_== 2) and
        (CDCLSatisfiable.satisfyingModel((A | A) & !A) must beNone) and
        (CDCLSatisfiable.satisfyingModel(A | !A).map(_.keySet) must_== Some(Set(A))) and
        (satisfies(
          (A | B) & !A & (!B | C),
          CDCLSatisfiable.satisfyingModel((A | A | B) & (!A | !A) & (!B | C | !B) & (A | !A | C))
        ) must beTrue)
    }
    "find a model, or none, with every restart strategy" in {
      val strategies = List(noRestart, luby, glucose, lubyWith(1), glucoseWith(1, 2.0))
      strategies.map(r => satisfies(sat2, CDCLSatisfiable.satisfyingModel(sat2, r))) must_== strategies.map(_ => true)
      strategies.map(r => CDCLSatisfiable.satisfyingModel(contradiction, r)) must_== strategies.map(_ => None)
      strategies.map(r => CDCLSatisfiable.satisfyingModel(pigeonhole, r)) must_== strategies.map(_ => None)
    }
    "find a model, or none, deciding with every branching heuristic" in {
      def solve(s: Sentence, h: BranchingHeuristic): Option[Model] =
        CDCLSatisfiable.cdcl(CNF(s), s.symbols, noRestart, 0.95, Some(h))
      heuristics.map { case (name, h) => name -> satisfies(sat2, solve(sat2, h)) } must_== heuristics.map(_._1 -> true)
      heuristics.map { case (name, h) => name -> solve(pigeonhole, h).isDefined } must_== heuristics.map(_._1 -> false)
    }
    "agree with DPLL on the wumpus knowledge base of section 7.4.3" in {
      import WumpusSentences._
      CDCLSatisfiable(kb) must beTrue
      CDCLSatisfiable(And(kb, P12)) must beFalse
      satisfies(kb, CDCLSatisfiable.satisfyingModel(kb)) must beTrue
      CDCLSatisfiable.satSolver(CNF(kb), kb.symbols).map(_.keySet) must_== Some(kb.symbols.toSet)
    }
    "follow the Luby sequence" in {
      (1 to 15).toList.map(lubySequence) must_== List(1, 1, 2, 1, 1, 2, 4, 1, 1, 2, 1, 1, 2, 4, 8)
    }
  }

  "the edge cases of satisfiability" should {
    "find no model of A & ~A, with DPLL and CDCL" in {
      DPLLSatisfiable(A & !A) must beFalse
      CDCLSatisfiable(A & !A) must beFalse
    }
    "satisfy a single symbol by making it true" in {
      DPLLSatisfiable.satisfyingModel(A).flatMap(_.get(A)) must beSome(true)
      CDCLSatisfiable.satisfyingModel(!A).flatMap(_.get(A)) must beSome(false)
    }
    "satisfy the empty set of clauses with the empty model, and no set with the empty clause" in {
      DPLLSatisfiable.solve(Set.empty[Clause]).map(_.isEmpty) must beSome(true)
      DPLLSatisfiable.solve(Set(Set.empty[Literal])) must beNone
    }
    "evaluate a sentence in the empty model as unknown, and a tautology clause as a tautology" in {
      Sentence.plTrue(A | B, Map.empty) must beNone
      CNF.isTautology(Set(Literal(A), Literal(A, positive = false))) must beTrue
    }
  }
}
