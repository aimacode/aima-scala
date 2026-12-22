package aima.core.exercises

import aima.core.logic.propositional._
import org.specs2.mutable.Specification

/**
 * Tests of the exercises new in the 4th edition, chapter 7 (Logical Agents), of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises4e07Spec extends Specification {
  import Exercises4e07Spec._

  // 4e/7/PENG
  "ch4e07_ex2: each English sentence is equivalent to exactly one of the logical sentences" in {
    val logic = List((c | b) & (!c | !b), c & !d, !a | !(b & d), d)
    // A = alive, B = at (0, 1), C = at (0, 0), D = Wumpus at (0, 1), as in the authors' answer
    val english = List(
      d,                     // Wumpus at (0, 1)
      (b & d) ==> !a,        // at (0, 1) and Wumpus at (0, 1) implies not alive
      c & !d,                // at (0, 0) and no Wumpus at (0, 1)
      (c | b) & !(c & b)     // at (0, 0) or at (0, 1), not both
    )
    val matches = english.map(s => logic.filter(f => equivalent(s, f)))
    matches.forall(_.size == 1) must beTrue
    matches.map(_.head).toSet must_== logic.toSet
  }

  // 4e/7/CNFZ
  "ch4e07_ex3: the valid steps of the conversion to CNF, and the worlds where the -ish procedure fails" in {
    val steps = List(
      (1, 'a') -> ((pp <=> q) <=> ((pp ==> q) & (q ==> pp))),
      (1, 'b') -> ((pp <=> q) <=> ((pp ==> q) | (q ==> pp))),
      (1, 'c') -> ((pp <=> q) <=> (pp & q)),
      (2, 'a') -> ((pp ==> q) <=> (pp | !q)),
      (2, 'b') -> ((pp ==> q) <=> (!pp | q)),
      (2, 'c') -> ((pp ==> q) <=> (!pp & q)),
      (3, 'a') -> (!(pp | q) <=> (!pp & !q)),
      (3, 'b') -> (!(pp | q) <=> (!pp | !q)),
      (3, 'c') -> (!(pp & q) <=> (!pp | !q)),
      (4, 'a') -> ((pp | (q & r)) <=> (pp | q | r)),
      (4, 'b') -> ((pp | (q & r)) <=> ((pp | q) & (pp | r))),
      (4, 'c') -> ((pp | (q & r)) <=> ((pp & q) | (pp & r)))
    )
    // as in the authors' answer
    steps.collect { case (k, s) if valid(s) => k } must_== List((1, 'a'), (2, 'b'), (3, 'a'), (3, 'c'), (4, 'b'))
    // (b) the stages of Convert-to-CNF-ish, each equivalent to the previous one but the last
    val stages = List(
      a <=> (c | d),
      (a ==> (c | d)) & ((c | d) ==> a),
      (a | !(c | d)) & ((c | d) | !a),
      (a | (!c & !d)) & ((c | d) | !a),
      (a | !c | !d) & (c | d | !a)
    )
    stages.zip(stages.tail).map { case (s, t) => equivalent(s, t) } must_== List(true, true, true, false)
    // (c) the worlds where input and output differ, as in the authors' answer
    val differ = for {
      x <- List(false, true)
      y <- List(false, true)
      z <- List(false, true)
      if Sentence.plTrue(stages.head, Map(a -> x, c -> y, d -> z)) != Sentence.plTrue(stages.last, Map(a -> x, c -> y, d -> z))
    } yield (x, y, z)
    differ must_== List((false, false, true), (false, true, false))
    // the library's conversion to CNF, unlike the -ish procedure, is equivalent to the input
    equivalent(stages.head, fromClauses(CNF(stages.head))) must beTrue
  }

  // 4e/7/UNCL
  "ch4e07_ex4: the eight clauses over A, B, C are unsatisfiable, and any seven of them are satisfiable" in {
    val clauses = for {
      x <- List(a, !a)
      y <- List(b, !b)
      z <- List(c, !c)
    } yield x | y | z
    val kb = Sentence.conjunction(clauses)
    DPLLSatisfiable(kb) must beFalse
    TTEntails(kb, a & !a) must beTrue
    // without any one of the clauses the set is satisfiable
    clauses.forall(clause => DPLLSatisfiable(Sentence.conjunction(clauses.filter(_ != clause)))) must beTrue
  }

  // 4e/7/DCSP
  "ch4e07_ex5: the pure symbols of the clauses, and the one that DPLL finds" in {
    val clauses  = CNF((c | d) & (c | !a) & (!d | a) & (!b | a))
    val symbols  = List(a, b, c, d)
    val literals = clauses.flatten.map(_.toString)
    val pure = symbols.collect {
      case s if literals.contains(s.name) != literals.contains("~" + s.name) => (s.name, literals.contains(s.name))
    }.toMap
    pure must_== Map("B" -> false, "C" -> true) // as in the authors' answer
    DPLLSatisfiable.findPureSymbol(symbols, clauses).map { case (s, value) => pure(s.name) == value } must beSome(true)
  }

  // 4e/7/LOGS
  "ch4e07_ex6: the hypothesis, the labeled examples and the tests of entailment and satisfiability" in {
    val (x1, x2, y) = (Symbol("X1"), Symbol("X2"), Symbol("Y"))
    val h0          = y <=> (x1 | x2)
    val e           = List((x1 & x2) ==> y, (x1 & !x2) ==> y, (!x1 & !x2) ==> !y)
    val models = for {
      u <- List(false, true)
      v <- List(false, true)
      w <- List(false, true)
    } yield Map(x1 -> u, x2 -> v, y -> w)
    def holds(s: Sentence, m: Model): Boolean = Sentence.plTrue(s, m).contains(true)
    // (i) every labeled example is false in exactly one model
    e.forall(s => models.count(m => !holds(s, m)) == 1) must beTrue
    // (j) the truth table of the authors' answer, and H0 entails the examples
    val (t, f) = (true, false)
    models.map(m => (e :+ h0).map(holds(_, m))) must_== List(
      List(t, t, t, t), List(t, t, f, f), List(t, t, t, f), List(t, t, t, t),
      List(t, f, t, f), List(t, t, t, t), List(f, t, t, f), List(t, t, t, t)
    )
    val examples = e(0) & e(1) & e(2)
    TTEntails(h0, examples) must beTrue
    // (k) only (iii) implements G, as in the authors' answer: it is true exactly when H entails the examples, here
    // for H0 and for a hypothesis that misses E2
    val right = List(h0, y <=> x2, y <=> !x1).foldLeft(Set(0, 1, 2, 3)) { (kept, h) =>
      val g = TTEntails(h, examples)
      val options = List(sat(h & examples), sat(h & !examples), !sat(h & !examples), !sat(h & examples))
      kept.filter(i => options(i) == g)
    }
    right must_== Set(2)
    // (l) the authors' answer says only (iv); (i) gives the label as well, since H and the inputs of U fix Y: checked
    // on U4 (label true under H0) and on a negative example
    List((!x1 & x2, true), (!x1 & !x2, false)).forall {
      case (u, label) =>
        val uy = u ==> y
        TTEntails(h0 & u, if (label) y else !y) &&
        List(sat(h0 & u & y), !sat(h0 | uy), !sat(h0 & uy), !sat(h0 & !uy)) == List(label, false, false, label)
    } must beTrue
  }
}

object Exercises4e07Spec {
  val a: Symbol = Symbol("A")
  val b: Symbol = Symbol("B")
  val c: Symbol = Symbol("C")
  val d: Symbol = Symbol("D")
  val pp: Symbol = Symbol("P")
  val q: Symbol = Symbol("Q")
  val r: Symbol = Symbol("R")

  def valid(s: Sentence): Boolean = TTEntails(True, s)

  def equivalent(x: Sentence, y: Sentence): Boolean = valid(x <=> y)

  def sat(s: Sentence): Boolean = DPLLSatisfiable(s)

  /** The conjunction of the clauses, each the disjunction of its literals. */
  def fromClauses(clauses: Set[Clause]): Sentence =
    Sentence.conjunction(clauses.toList.map { clause =>
      Sentence.disjunction(clause.toList.map(l => if (l.positive) l.symbol else Not(l.symbol)))
    })
}
