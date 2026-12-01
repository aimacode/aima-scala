package aima.core.logic.fol

import org.specs2.mutable.Specification

/**
  * FOL-FC-ASK and FOL-BC-ASK on the crime knowledge base of section 9.3.1.
  *
  * @author Donato Meoli
  */
class ChainingSpec extends Specification {
  import CrimeKB._

  "FOL-FC-ASK" should {
    "prove that West is a criminal" in {
      FOLFCAsk(kb, atom("Criminal", x)).map(Subst.term(_, x)) must_== Some(West)
    }
    "prove the ground sentences inferred on the way, as Hostile(Nono)" in {
      List(atom("Hostile", Nono), atom("Weapon", M1), atom("Sells", West, M1, Nono)).map(FOLFCAsk(kb, _).isDefined) must_==
        List(true, true, true)
    }
    "fail on a sentence that cannot be inferred" in {
      FOLFCAsk(kb, atom("Criminal", Nono)) must beNone
    }
    "standardize the rules apart from the query" in {
      FOLFCAsk(kb, atom("Sells", x, y, z)).map(th => List(x, y, z).map(Subst.term(th, _))) must_==
        Some(List(West, M1, Nono))
    }
  }

  "FOL-BC-ASK" should {
    "prove that West is a criminal" in {
      FOLBCAsk(kb, atom("Criminal", x)).map(Subst.term(_, x)).toList must_== List(West)
    }
    "find every answer to a query" in {
      FOLBCAsk(kb, atom("Hostile", y)).map(Subst.term(_, y)).toList must_== List(Nono)
    }
    "find no answer to a sentence that cannot be proved" in {
      FOLBCAsk(kb, atom("Criminal", Nono)) must beEmpty
    }
    "answer a ground query with a substitution" in {
      FOLBCAsk(kb, atom("Weapon", M1)).nonEmpty must beTrue
    }
  }

  "APPEND" should {
    def list(elements: Term*): Term = Append.list(elements: _*)
    val one   = Constant("1")
    val two   = Constant("2")
    val three = Constant("3")

    "append [1] and [2, 3] into [1, 2, 3]" in {
      Append(list(one), list(two, three), z).map(Subst.term(_, z)).toList must_== List(list(one, two, three))
    }
    "check that [1, 2, 3] is [1] followed by [2, 3], and not [2] followed by [3]" in {
      (Append(list(one), list(two, three), list(one, two, three)).nonEmpty, Append(list(two), list(three), list(one, two, three)).nonEmpty) must_==
        ((true, false))
    }
    "find the three ways of splitting [1, 2] into two lists" in {
      Append(x, y, list(one, two)).map(th => (Subst.term(th, x), Subst.term(th, y))).toList must_== List(
        (list(), list(one, two)),
        (list(one), list(two)),
        (list(one, two), list())
      )
    }
    "call its continuation on each solution" in {
      // Append(x, y, [1, 2]) and then Append(y, x, [2, 1]): only the split [1] and [2] is a rotation of [2, 1]
      val rotations = Append.append(x, y, list(one, two), Map.empty, 0) { th =>
        Append.append(y, x, list(two, one), th, 100)(LazyList(_))
      }
      rotations.map(th => (Subst.term(th, x), Subst.term(th, y))).toList must_== List((list(one), list(two)))
    }
  }

  "the edge cases of chaining" should {
    "find nothing in the empty KB" in {
      FOLFCAsk(Nil, atom("Criminal", x)) must beNone
      FOLBCAsk(Nil, atom("Criminal", x)) must beEmpty
    }
    "answer a fact of the KB with the empty substitution" in {
      FOLBCAsk(kb, atom("Missile", M1)).headOption must beSome(Map.empty[Variable, Term])
      FOLFCAsk(kb, atom("Missile", M1)) must beSome(Map.empty[Variable, Term])
    }
    "not prove what the KB does not entail" in {
      FOLFCAsk(kb, atom("Criminal", Nono)) must beNone
      FOLBCAsk(kb, atom("Criminal", Nono)) must beEmpty
    }
  }
}
