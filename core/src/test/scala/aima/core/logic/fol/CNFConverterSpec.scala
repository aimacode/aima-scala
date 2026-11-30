package aima.core.logic.fol

import org.specs2.mutable.Specification

/**
  * The conversion to conjunctive normal form of section 9.5.1, on "everyone who loves all animals is loved by
  * someone", and subsumption (section 9.5.6).
  *
  * @author Donato Meoli
  */
class CNFConverterSpec extends Specification {
  import CrimeKB.{atom, x, y}

  def atomic(name: String, args: Term*): FOLSentence = AtomicSentence(atom(name, args: _*))

  def clauses(s: FOLSentence): List[String] = CNFConverter(s).map(_.mkString(" | "))

  val A: Constant        = Constant("A")
  val B: Constant        = Constant("B")
  val Socrates: Constant = Constant("Socrates")

  "The conversion to CNF" should {
    "give the two clauses of section 9.5.1 for everyone who loves all animals is loved by someone" in {
      val lovers = ForAll(x, ForAll(y, atomic("Animal", y) ==> atomic("Loves", x, y)) ==> Exists(y, atomic("Loves", y, x)))
      clauses(lovers) must_== List("Animal(SK1(x)) | Loves(SK2(x), x)", "~Loves(x, SK1(x)) | Loves(SK2(x), x)")
    }
    "move a negation inwards through an existential quantifier" in {
      clauses(!Exists(x, atomic("P", x))) must_== List("~P(x)")
    }
    "replace an existential variable outside any universal quantifier by a Skolem constant" in {
      (clauses(Exists(x, atomic("P", x) & atomic("Q", x))) must_== List("P(SK1)", "Q(SK1)")) and
        (clauses(Exists(y, ForAll(x, atomic("Loves", x, y)))) must_== List("Loves(x, SK1)"))
    }
    "replace an existential variable inside a universal quantifier by a Skolem function" in {
      clauses(ForAll(x, Exists(y, atomic("Loves", x, y)))) must_== List("Loves(x, SK1(x))")
    }
    "eliminate a biconditional" in {
      clauses(atomic("P", A) <=> atomic("Q", A)) must_== List("~P(A) | Q(A)", "~Q(A) | P(A)")
    }
    "distribute the disjunction over the conjunction" in {
      clauses(atomic("P", A) | (atomic("Q", A) & atomic("R", A))) must_== List("P(A) | Q(A)", "P(A) | R(A)")
    }
    "rename the variable of a second quantifier" in {
      CNFConverter.standardizeVariables(ForAll(x, atomic("P", x)) | ForAll(x, atomic("Q", x))).toString must_==
        "(ForAll(x, P(x)) | ForAll(x1, Q(x1)))"
    }
    "give clauses that resolution can use, proving that Socrates is mortal" in {
      val kb = CNFConverter(List(ForAll(x, atomic("Man", x) ==> atomic("Mortal", x)), atomic("Man", Socrates)))
      (FOLResolution(kb, List(atom("Mortal", Socrates))) must beTrue) and
        (FOLResolution(kb, List(atom("Mortal", A))) must beFalse)
    }
  }

  "Subsumption" should {
    def lit(name: String, args: Term*): FOLLiteral    = FOLLiteral(atom(name, args: _*))
    def negLit(name: String, args: Term*): FOLLiteral = FOLLiteral(atom(name, args: _*), positive = false)

    "let P(x) subsume P(A) and P(A) | Q(B), but not P(A) subsume P(x)" in {
      (Subsumption.subsumes(List(lit("P", x)), List(lit("P", A))) must beTrue) and
        (Subsumption.subsumes(List(lit("P", x)), List(lit("P", A), lit("Q", B))) must beTrue) and
        (Subsumption.subsumes(List(lit("P", A)), List(lit("P", x))) must beFalse)
    }
    "bind a variable to one term only, and respect the sign of the literals" in {
      (Subsumption.subsumes(List(lit("P", x), lit("Q", x)), List(lit("P", A), lit("Q", B))) must beFalse) and
        (Subsumption.subsumes(List(lit("P", x), lit("Q", x)), List(lit("P", A), lit("Q", A), lit("R", B))) must beTrue) and
        (Subsumption.subsumes(List(negLit("P", x)), List(lit("P", A))) must beFalse)
    }
    "delete the subsumed clauses, and the second of two variants" in {
      val clauseSet = List(
        List(lit("P", A), lit("Q", B)),
        List(lit("P", x)),
        List(lit("Q", B), lit("R", A)),
        List(negLit("P", A)),
        List(lit("P", y))
      )
      Subsumption(clauseSet).map(_.mkString(" | ")) must_== List("P(x)", "Q(B) | R(A)", "~P(A)")
    }
  }
}
