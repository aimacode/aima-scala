package aima.core.logic.fol

import org.specs2.mutable.Specification

/**
  * The Martelli-Montanari unification on the examples of section 9.2.2 and of aima-python's test_logic.py.
  *
  * @author Donato Meoli
  */
class UnifyMMSpec extends Specification {
  import CrimeKB._

  val u: Variable = Variable("u")
  val A: Constant = Constant("A")
  val B: Constant = Constant("B")
  val a: Constant = Constant("a")

  def f(args: Term*): Term = Function("F", args.toList)
  def g(args: Term*): Term = Function("G", args.toList)

  "UNIFY-MM" should {
    "unify a variable with itself or with a constant" in {
      UnifyMM.terms(x, x) must beSome(Map.empty[Variable, Term])
      UnifyMM.terms(x, Constant("3")) must beSome(Map[Variable, Term](x -> Constant("3")))
    }
    "unify the lists of equations of a conjunction" in {
      val (four, six) = (Constant("4"), Constant("6"))
      UnifyMM.equations(List(x -> six, four -> y, y -> four)) must beSome(Map[Variable, Term](x -> six, y -> four))
      UnifyMM(atom("A", x), atom("A", B)) must beSome(Map[Variable, Term](x -> B))
      UnifyMM.equations(List(x -> A, B -> y)) must beSome(Map[Variable, Term](x -> A, y -> B))
    }
    "return a substitution in solved form" in {
      UnifyMM(atom("P", f(x, z), g(u, z)), atom("P", f(y, a), y)) must beSome(
        Map[Variable, Term](x -> g(u, a), z -> a, y -> g(u, a))
      )
      UnifyMM(atom("P", A, x, f(g(y))), atom("P", z, f(z), f(u))) must beSome(
        Map[Variable, Term](z -> A, x -> f(A), u -> g(y))
      )
      UnifyMM(atom("P", x, A, f(g(y))), atom("P", f(z), z, f(u))) must beSome(
        Map[Variable, Term](x -> f(A), z -> A, u -> g(y))
      )
    }
    "agree with UNIFY on the examples of section 9.2.2" in {
      UnifyMM(knows(John, x), knows(John, Jane)) must_== Unify(knows(John, x), knows(John, Jane))
      UnifyMM(knows(John, x), knows(y, Bill)) must_== Unify(knows(John, x), knows(y, Bill))
      UnifyMM(knows(John, x), knows(y, mother(y))) must beSome(Map[Variable, Term](y -> John, x -> mother(John)))
      UnifyMM(knows(John, x), knows(x, Elizabeth)) must beNone
      UnifyMM(knows(John, z), knows(y, z)) must beSome(Map[Variable, Term](y -> John))
    }
    "fail the occur check and on different symbols" in {
      UnifyMM.terms(x, mother(x)) must beNone
      UnifyMM.terms(f(x), g(x)) must beNone
      UnifyMM(knows(John, x), atom("Likes", John, x)) must beNone
    }
  }
}
