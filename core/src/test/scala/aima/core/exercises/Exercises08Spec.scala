package aima.core.exercises

import aima.core.logic.fol._
import org.specs2.mutable.Specification

/**
 * Tests of the exercises of chapter 8 (First-Order Logic) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises08Spec extends Specification {
  import Exercises08Spec._

  // 8-First-Order-Logic/ex_17
  "ch08_ex17: backward and forward chaining give the same answers about the family tree" in {
    val people = parents.flatMap { case (p, c) => List(p, c) }.distinct
    def both(name: String, ask: Term => List[Term]): (Set[String], Set[String]) = {
      val v  = Variable("v")
      val bc = FOLBCAsk(family, atom(name, ask(v): _*)).map(theta => Subst.term(theta, v).toString).toSet
      // forward chaining confirms every answer, and rejects three people that are not one
      val others = people.filterNot(bc.contains).take(3)
      val fc = (bc.toList ++ others).filter(p => FOLFCAsk(family, atom(name, ask(Constant(p)): _*)).isDefined).toSet
      (bc, fc)
    }
    val grandchildren = both("Grandparent", v => List(Constant("Elizabeth"), v))
    val greats        = both("GreatGrandparent", v => List(v, Constant("Zara")))
    val ancestors     = both("Ancestor", v => List(v, Constant("Eugenie")))
    grandchildren._1 must beEqualTo(grandchildren._2)
    grandchildren._1 must beEqualTo(Set("Beatrice", "Eugenie", "Harry", "James", "Louise", "Peter", "William", "Zara"))
    greats._1 must beEqualTo(greats._2)
    greats._1 must beEqualTo(Set("George", "Mum"))
    ancestors._1 must beEqualTo(ancestors._2)
    ancestors._1 must beEqualTo(Set("Andrew", "Elizabeth", "George", "Mum", "Philip", "Sarah"))
  }

  // 8-First-Order-Logic/ex_33
  "ch08_ex33: the four-bit adder circuit adds every pair of 4-bit numbers" in {
    (for { x <- (0 until 16).toList; y <- (0 until 16).toList } yield bitsValue(add4(x, y)) == x + y).forall(b => b) must beTrue
  }

  // 8-First-Order-Logic/ex_34
  "ch08_ex34: the one-bit and the four-bit adders made of gate predicates add" in {
    val oneBit = for { x <- List(0, 1); y <- List(0, 1); z <- List(0, 1) } yield {
      val (s, co) = (Variable("s"), Variable("co"))
      val theta = FOLBCAsk(adder, atom("FullAdder", bit(x), bit(y), bit(z), s, co)).headOption
      theta.map(t => bitsValue(List(Subst.term(t, co), Subst.term(t, s)))).contains(x + y + z)
    }
    oneBit.forall(b => b) must beTrue
    List((0, 0), (5, 9), (15, 15), (7, 8), (12, 6), (3, 14)).forall { case (x, y) => bitsValue(add4(x, y)) == x + y } must
      beTrue
  }
}

object Exercises08Spec {
  def atom(name: String, args: Term*): Predicate = Predicate(name, args.toList)

  val parents: List[(String, String)] = List(
    "George" -> "Elizabeth", "George" -> "Margaret", "Mum" -> "Elizabeth", "Mum" -> "Margaret",
    "Elizabeth" -> "Charles", "Elizabeth" -> "Anne", "Elizabeth" -> "Andrew", "Elizabeth" -> "Edward",
    "Philip" -> "Charles", "Philip" -> "Anne", "Philip" -> "Andrew", "Philip" -> "Edward",
    "Spencer" -> "Diana", "Kydd" -> "Diana", "Diana" -> "William", "Diana" -> "Harry", "Charles" -> "William",
    "Charles" -> "Harry", "Anne" -> "Peter", "Anne" -> "Zara", "Mark" -> "Peter", "Mark" -> "Zara",
    "Andrew" -> "Beatrice", "Andrew" -> "Eugenie", "Sarah" -> "Beatrice", "Sarah" -> "Eugenie",
    "Edward" -> "Louise", "Edward" -> "James", "Sophie" -> "Louise", "Sophie" -> "James"
  )

  /** The family tree with the kinship rules as definite clauses. */
  val family: List[DefiniteClause] = {
    val (x, y, z) = (Variable("x"), Variable("y"), Variable("z"))
    parents.map { case (p, c) => DefiniteClause.fact(atom("Parent", Constant(p), Constant(c))) } ++ List(
      DefiniteClause(List(atom("Parent", x, y), atom("Parent", y, z)), atom("Grandparent", x, z)),
      DefiniteClause(List(atom("Parent", x, y), atom("Grandparent", y, z)), atom("GreatGrandparent", x, z)),
      DefiniteClause(List(atom("Parent", x, y)), atom("Ancestor", x, y)),
      DefiniteClause(List(atom("Parent", x, y), atom("Ancestor", y, z)), atom("Ancestor", x, z))
    )
  }

  val (zero, one) = (Constant("O"), Constant("I"))

  def bit(b: Int): Term = if (b == 1) one else zero

  /** The truth tables of the gates, and the full adder and the four-bit adder built from them. */
  val adder: List[DefiniteClause] = {
    val tables = for { p <- List(0, 1); q <- List(0, 1) } yield List(
      DefiniteClause.fact(atom("And", bit(p), bit(q), bit(p & q))),
      DefiniteClause.fact(atom("Or", bit(p), bit(q), bit(p | q))),
      DefiniteClause.fact(atom("Xor", bit(p), bit(q), bit(p ^ q)))
    )
    val List(a, b, c, s, co, x, y, z) = List("a", "b", "c", "s", "co", "x", "y", "z").map(Variable(_))
    val fullAdder = DefiniteClause(
      List(atom("Xor", a, b, x), atom("Xor", x, c, s), atom("And", a, b, y), atom("And", x, c, z), atom("Or", y, z, co)),
      atom("FullAdder", a, b, c, s, co)
    )
    val as = (0 to 3).toList.map(i => Variable(s"a$i"))
    val bs = (0 to 3).toList.map(i => Variable(s"b$i"))
    val ss = (0 to 3).toList.map(i => Variable(s"s$i"))
    val cs = (1 to 4).toList.map(i => Variable(s"c$i"))
    val carriesIn = zero :: cs.take(3)
    val add4 = DefiniteClause(
      (0 to 3).toList.map(i => atom("FullAdder", as(i), bs(i), carriesIn(i), ss(i), cs(i))),
      atom("Add4", (as.reverse ++ bs.reverse ++ (cs(3) :: ss.reverse)): _*)
    )
    tables.flatten ++ List(fullAdder, add4)
  }

  /** The output bits, carry first, of the four-bit adder on x and y. */
  def add4(x: Int, y: Int): List[Term] = {
    val outputs = List("c4", "s3", "s2", "s1", "s0").map(Variable(_))
    val inputs  = (3 to 0 by -1).map(i => bit((x >> i) & 1)).toList ++ (3 to 0 by -1).map(i => bit((y >> i) & 1)).toList
    FOLBCAsk(adder, atom("Add4", inputs ++ outputs: _*)).headOption.toList.flatMap(t => outputs.map(Subst.term(t, _)))
  }

  def bitsValue(bits: List[Term]): Int = if (bits.isEmpty) -1 else bits.foldLeft(0)((n, b) => 2 * n + (if (b == one) 1 else 0))
}
