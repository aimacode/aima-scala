package aima.core.logic.fol

import org.specs2.mutable.Specification

/**
  * The unification examples of section 9.2.2.
  *
  * @author Donato Meoli
  */
class UnifySpec extends Specification {
  import CrimeKB._

  private def resolved(theta: Option[Substitution], vars: Variable*): Option[List[Term]] =
    theta.map(th => vars.toList.map(Subst.term(th, _)))

  "UNIFY" should {
    "unify Knows(John, x) and Knows(John, Jane) with {x/Jane}" in {
      Unify(knows(John, x), knows(John, Jane)) must_== Some(Map(x -> Jane))
    }
    "unify Knows(John, x) and Knows(y, Bill) with {x/Bill, y/John}" in {
      Unify(knows(John, x), knows(y, Bill)) must_== Some(Map(x -> Bill, y -> John))
    }
    "unify Knows(John, x) and Knows(y, Mother(y)) with {y/John, x/Mother(John)}" in {
      resolved(Unify(knows(John, x), knows(y, mother(y))), x, y) must_== Some(List(mother(John), John))
    }
    "fail on Knows(John, x) and Knows(x, Elizabeth)" in {
      Unify(knows(John, x), knows(x, Elizabeth)) must beNone
    }
    "unify Knows(John, x) and Knows(x17, Elizabeth), once standardized apart" in {
      val x17 = Variable("x17")
      Unify(knows(John, x), knows(x17, Elizabeth)) must_== Some(Map(x -> Elizabeth, x17 -> John))
    }
    "give a most general unifier for Knows(John, z) and Knows(y, z)" in {
      Unify(knows(John, z), knows(y, z)) must_== Some(Map(y -> John))
    }
    "fail the occur check on x and Mother(x)" in {
      Unify.terms(x, mother(x), Some(Map.empty)) must beNone
    }
    "fail on different predicate or function symbols" in {
      (Unify(knows(John, x), atom("Likes", John, x)), Unify.terms(mother(x), Function("Father", List(x)), Some(Map.empty))) must_==
        ((None, None))
    }
  }

  "the edge cases of UNIFY" should {
    "unify an atom with itself by the empty substitution" in {
      Unify(knows(John, x), knows(John, x)) must beSome(Map.empty[Variable, Term])
    }
    "fail on different predicates and on different arities" in {
      Unify(atom("Knows", John, x), atom("Loves", John, x)) must beNone
      Unify(atom("Knows", John, x), atom("Knows", John)) must beNone
    }
    "fail on two different constants" in {
      Unify(knows(John, Jane), knows(John, Bill)) must beNone
    }
  }
}
