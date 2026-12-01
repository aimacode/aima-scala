package aima.core.logic.propositional

import org.specs2.mutable.Specification

import scala.util.Random

/**
  * @author Donato Meoli
  */
class WalkSATSpec extends Specification {
  import WumpusSentences._

  private def satisfies(model: Model, clauses: Set[Clause]): Boolean =
    clauses.forall(c => DPLLSatisfiable.clauseValue(c, model).contains(true))

  "WALKSAT" should {
    "find a model of the wumpus KB of section 7.4.3" in {
      val clauses = CNF(kb)
      WalkSAT(clauses, 0.5, 1000, new Random(42L)).map(satisfies(_, clauses)) must_== Some(true)
    }
    "find a model with random walk moves only" in {
      val clauses = CNF(kb)
      WalkSAT(clauses, 1.0, 10000, new Random(7L)).map(satisfies(_, clauses)) must_== Some(true)
    }
    "give up on an unsatisfiable set of clauses" in {
      val clauses = CNF(And(kb, P12))
      WalkSAT(clauses, 0.5, 200, new Random(42L)) must beNone
    }
    "be reproducible with the same seed" in {
      val clauses = CNF(kb)
      WalkSAT(clauses, 0.5, 1000, new Random(3L)) must_== WalkSAT(clauses, 0.5, 1000, new Random(3L))
    }
  }

  "the edge cases of WalkSAT" should {
    "find no model of contradictory unit clauses within the flips" in {
      WalkSAT(CNF(B11 & !B11), 0.5, 100, new Random(1L)) must beNone
    }
    "satisfy the empty set of clauses" in {
      WalkSAT(Set.empty[Clause], 0.5, 10, new Random(1L)) must_== Some(Map.empty[Symbol, Boolean])
    }
  }
}
