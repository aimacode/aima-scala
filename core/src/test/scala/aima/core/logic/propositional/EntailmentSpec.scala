package aima.core.logic.propositional

import org.specs2.mutable.Specification

/**
  * TT-ENTAILS?, PL-RESOLUTION and DPLL-SATISFIABLE? on the wumpus knowledge base of section 7.4.3.
  *
  * @author Donato Meoli
  */
class EntailmentSpec extends Specification {
  import WumpusSentences._

  private val entailed    = List[Sentence](Not(P12), Not(P21), Or(P22, P31), B21)
  private val notEntailed = List[Sentence](P22, Not(P22), P31, P12)

  "CNF" should {
    "turn B1,1 <=> (P1,2 | P2,1) into the three clauses of section 7.5.2" in {
      CNF(R2) must_== Set(
        Set(Literal(B11, positive = false), Literal(P12), Literal(P21)),
        Set(Literal(P12, positive = false), Literal(B11)),
        Set(Literal(P21, positive = false), Literal(B11))
      )
    }
  }

  "PL-TRUE?" should {
    "evaluate a sentence in a partial model" in {
      Sentence.plTrue(Or(P12, P21), Map(P12 -> true)) must_== Some(true)
      Sentence.plTrue(And(P12, P21), Map(P12 -> true)) must_== None
      Sentence.plTrue(R2, Map(B11 -> false, P12 -> false, P21 -> false)) must_== Some(true)
    }
  }

  "TT-ENTAILS?" should {
    "prove that there is no pit in [1,2] and [2,1], and one in [2,2] or [3,1]" in {
      entailed.map(TTEntails(kb, _)) must_== entailed.map(_ => true)
    }
    "not prove what the KB leaves open" in {
      notEntailed.map(TTEntails(kb, _)) must_== notEntailed.map(_ => false)
    }
  }

  "PL-RESOLUTION" should {
    "prove that there is no pit in [1,2] and [2,1], and one in [2,2] or [3,1]" in {
      entailed.map(PLResolution(kb, _)) must_== entailed.map(_ => true)
    }
    "not prove what the KB leaves open" in {
      notEntailed.map(PLResolution(kb, _)) must_== notEntailed.map(_ => false)
    }
    "resolve two clauses on a pair of complementary literals" in {
      PLResolution.plResolve(Set(Literal(P22), Literal(P31)), Set(Literal(P22, positive = false))) must_==
        Set(Set(Literal(P31)))
    }
  }

  "DPLL-SATISFIABLE?" should {
    "find the KB satisfiable, and its conjunction with a pit in [1,2] unsatisfiable" in {
      DPLLSatisfiable(kb) must beTrue
      DPLLSatisfiable(And(kb, P12)) must beFalse
    }
    "return a model of the KB" in {
      DPLLSatisfiable.satisfyingModel(kb).map(m => Sentence.plTrue(kb, m)) must_== Some(Some(true))
    }
    "agree with TT-ENTAILS? on entailment" in {
      (entailed ++ notEntailed).map(DPLLSatisfiable.entails(kb, _)) must_==
        (entailed ++ notEntailed).map(TTEntails(kb, _))
    }
  }

  "a PropKB" should {
    "answer the queries of section 7.4.3" in {
      val propKB = PropKB(R1, R2, R3, R4, R5)
      entailed.map(propKB.ask) must_== entailed.map(_ => true)
      notEntailed.map(propKB.ask) must_== notEntailed.map(_ => false)
    }
  }
}
