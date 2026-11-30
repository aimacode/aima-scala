package aima.core.logic.fol

import org.specs2.mutable.Specification

/**
  * Resolution, demodulation and paramodulation on the examples of section 9.5 and of aima-python's test_logic.py:
  * "curiosity killed the cat" in conjunctive normal form (figure 9.12, the 4th edition 9.11 and 9.12), the crime
  * knowledge base (figure 9.11 of the 4th edition, 9.10 of the 3rd) and the examples of section 9.5.5.
  *
  * @author Donato Meoli
  */
class FOLResolutionSpec extends Specification {
  import CrimeKB._
  import FOLResolution._

  def pos(name: String, args: Term*): FOLLiteral = FOLLiteral(atom(name, args: _*))
  def neg(name: String, args: Term*): FOLLiteral = FOLLiteral(atom(name, args: _*), positive = false)
  def fn(name: String, args: Term*): Term        = Function(name, args.toList)

  val Jack: Constant      = Constant("Jack")
  val Tuna: Constant      = Constant("Tuna")
  val Curiosity: Constant = Constant("Curiosity")

  def F(t: Term): Term = fn("F", t)
  def G(t: Term): Term = fn("G", t)

  val cat: List[FOLClause] = List(
    List(pos("Animal", F(x)), pos("Loves", G(x), x)),
    List(neg("Loves", x, F(x)), pos("Loves", G(x), x)),
    List(neg("Loves", y, x), neg("Animal", z), neg("Kills", x, z)),
    List(neg("Animal", x), pos("Loves", Jack, x)),
    List(pos("Kills", Jack, Tuna), pos("Kills", Curiosity, Tuna)),
    List(pos("Cat", Tuna)),
    List(neg("Cat", x), pos("Animal", x))
  )

  /** The definite clauses of the crime KB, as disjunctions of the negated premises and of the conclusion. */
  val west: List[FOLClause] =
    kb.map(c => c.premises.map(p => FOLLiteral(p, positive = false)) :+ FOLLiteral(c.conclusion))

  "FOL resolution" should {
    "prove that Curiosity killed the cat" in {
      FOLResolution(cat, List(atom("Kills", Curiosity, Tuna))) must beTrue
    }
    "not prove that Jack killed the cat within 800 clauses" in {
      FOLResolution(cat, List(atom("Kills", Jack, Tuna)), equality = false, maxClauses = 800) must beFalse
    }
    "prove that West is a criminal, and that someone is, but not that Nono is" in {
      FOLResolution(west, List(atom("Criminal", West))) must beTrue
      FOLResolution(west, List(atom("Criminal", x))) must beTrue
      FOLResolution(west, List(atom("Criminal", Nono))) must beFalse
    }
    "resolve two clauses on a pair of complementary literals after standardizing them apart" in {
      resolvents(List(neg("Missile", x), pos("Weapon", x)), List(pos("Missile", M1)), "0") must_==
        List(List(pos("Weapon", M1)))
    }
    "factor two literals that unify" in {
      factors(List(pos("Knows", John, x), pos("Knows", y, Jane))) must_== List(List(pos("Knows", John, Jane)))
    }
    "see the clauses equal up to the order of the literals and the names of the variables as the same" in {
      canonical(List(pos("P", x), neg("Q", x, y))) must_== canonical(List(neg("Q", z, x), pos("P", z)))
    }
  }

  "demodulation and paramodulation" should {
    val Bella = Constant("Bella")
    "rewrite Birthdate(Father(Father(Bella)), 1926) with Father(Father(x)) = PaternalGrandfather(x)" in {
      demodulate(
        atom("Equal", fn("Father", fn("Father", x)), fn("PaternalGrandfather", x)),
        List(pos("Birthdate", fn("Father", fn("Father", Bella)), Constant("1926")))
      ) must_== List(pos("Birthdate", fn("PaternalGrandfather", Bella), Constant("1926")))
    }
    "paramodulate P(F(x, B), x) | Q(x) with F(A, y) = y | R(y) into P(B, A) | Q(A) | R(B)" in {
      val (a, b) = (Constant("A"), Constant("B"))
      val results = paramodulate(
        List(pos("Equal", fn("F", a, y), y), pos("R", y)),
        List(pos("P", fn("F", x, b), x), pos("Q", x)),
        "0"
      )
      results.map(_.toSet).contains(Set(pos("P", b, a), pos("Q", a), pos("R", b))) must beTrue
    }
    "prove P(B) from F(A) = B and P(F(A)) only with equality" in {
      val (a, b) = (Constant("A"), Constant("B"))
      val equal  = List(List(pos("Equal", fn("F", a), b)), List(pos("P", fn("F", a))))
      FOLResolution(equal, List(atom("P", b))) must beFalse
      FOLResolution(equal, List(atom("P", b)), equality = true, maxClauses = 5000) must beTrue
    }
  }
}
