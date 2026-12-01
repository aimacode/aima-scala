package aima.core.logic.fol

import org.specs2.mutable.Specification

/** The edge cases of first-order inference: a query that is already a fact, the empty list, the empty substitution,
  * a single clause, an empty or contradictory set of clauses, and equations that rewrite nothing.
  *
  * @author Donato Meoli
  */
class FirstOrderEdgeCasesSpec extends Specification {
  import CrimeKB.{atom, x, y}
  import FOLResolution.FOLClause

  val A: Constant = Constant("A")
  val B: Constant = Constant("B")
  val C: Constant = Constant("C")

  def pos(name: String, args: Term*): FOLLiteral = FOLLiteral(atom(name, args: _*))
  def neg(name: String, args: Term*): FOLLiteral = FOLLiteral(atom(name, args: _*), positive = false)

  val noSubstitution: Substitution = Map.empty

  "FOL-FC-ASK" should {
    "answer at once, with the empty substitution, a query that is a fact of the knowledge base" in {
      FOLFCAsk(List(DefiniteClause.fact(atom("P", A))), atom("P", A)) must beSome(noSubstitution)
    }
  }

  "APPEND" should {
    "append the empty list to the empty list, giving the empty list" in {
      Append(Append.EmptyList, Append.EmptyList, x).map(Subst.term(_, x)).toList must_== List(Append.EmptyList)
    }
  }

  "SUBST" should {
    "leave a term as it is under the empty substitution" in {
      Subst.term(noSubstitution, Function("F", List(x, A))) must_== Function("F", List(x, A))
    }
    "leave a variable that the substitution does not bind" in {
      Subst.atom(Map(y -> A), atom("P", x)) must_== atom("P", x)
    }
  }

  "The conversion to CNF" should {
    "give the unit clause of an atomic sentence" in {
      CNFConverter(AtomicSentence(atom("P", A))) must_== List(List(pos("P", A)))
    }
    "leave a sentence that is already a clause as it is" in {
      CNFConverter(AtomicSentence(atom("P", A)) | !AtomicSentence(atom("Q", B))) must_==
        List(List(pos("P", A), neg("Q", B)))
    }
  }

  "Resolution" should {
    "prove nothing from the empty set of clauses" in {
      FOLResolution(Nil, List(atom("P", A))) must beFalse
    }
    "prove a query that is already a clause" in {
      FOLResolution(List(List(pos("P", A))), List(atom("P", A))) must beTrue
    }
    "prove a query from a contradictory set of clauses that the query takes part in" in {
      val contradictory: List[FOLClause] =
        List(List(neg("P", x), pos("Q", x)), List(pos("P", A)), List(neg("Q", A)))
      FOLResolution(contradictory, List(atom("Q", A))) must beTrue
    }
  }

  "Demodulation" should {
    "leave a clause without instances of the left side of the equation as it is" in {
      val clause = List(pos("P", A))
      FOLResolution.demodulate(atom("Equal", Function("F", List(x)), x), clause) must_== clause
    }
  }

  "Paramodulation" should {
    "derive nothing when no subterm unifies with a side of the equation" in {
      FOLResolution.paramodulate(List(pos("Equal", A, B)), List(pos("P", C)), "s") must beEmpty
    }
  }

  "Subsumption" should {
    "keep nothing of the empty list of clauses" in {
      Subsumption(Nil) must beEmpty
    }
    "keep a single clause" in {
      val clause = List(pos("P", x), neg("Q", A))
      Subsumption(List(clause)) must_== List(clause)
    }
    "let the empty clause subsume every clause" in {
      Subsumption.subsumes(Nil, List(pos("P", A))) must beTrue
    }
  }
}
