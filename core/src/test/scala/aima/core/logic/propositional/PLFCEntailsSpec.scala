package aima.core.logic.propositional

import org.specs2.mutable.Specification

object HornKB {
  val P: Symbol = Symbol("P")
  val Q: Symbol = Symbol("Q")
  val L: Symbol = Symbol("L")
  val M: Symbol = Symbol("M")
  val A: Symbol = Symbol("A")
  val B: Symbol = Symbol("B")
  val Z: Symbol = Symbol("Z")

  /** The Horn knowledge base of figure 7.16. */
  val kb: List[DefiniteClause] = List(
    DefiniteClause(List(P), Q),
    DefiniteClause(List(L, M), P),
    DefiniteClause(List(B, L), M),
    DefiniteClause(List(A, P), L),
    DefiniteClause(List(A, B), L),
    DefiniteClause.fact(A),
    DefiniteClause.fact(B)
  )
}

/**
  * @author Donato Meoli
  */
class PLFCEntailsSpec extends Specification {
  import HornKB._

  "PL-FC-ENTAILS?" should {
    "prove Q from the Horn KB of figure 7.16" in {
      PLFCEntails(kb, Q) must beTrue
    }
    "prove every symbol of the KB, a fact or a conclusion" in {
      List(A, B, L, M, P).map(PLFCEntails(kb, _)) must_== List(true, true, true, true, true)
    }
    "not prove a symbol that no clause concludes" in {
      PLFCEntails(kb, Z) must beFalse
    }
    "not prove Q without the fact B" in {
      PLFCEntails(kb.filterNot(_ == DefiniteClause.fact(B)), Q) must beFalse
    }
    "agree with TT-ENTAILS? on the same KB" in {
      val sentence = Sentence.conjunction(kb.map(_.toSentence))
      List(Q, Z).map(TTEntails(sentence, _)) must_== List(true, false)
    }
  }

  "the edge cases of forward chaining" should {
    "prove a fact of the KB at once" in {
      PLFCEntails(kb, A) must beTrue
    }
    "prove nothing from the empty KB" in {
      PLFCEntails(Nil, Q) must beFalse
    }
    "prove nothing about a symbol the KB does not mention" in {
      PLFCEntails(kb, Symbol("Unknown")) must beFalse
    }
  }
}
