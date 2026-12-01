package aima.core.exercises

import aima.core.environment.wumpus.{
  Grid,
  OneCNFWumpusAgentProgram,
  OneCNFWumpusState,
  Room,
  WumpusCave,
  WumpusKB,
  WumpusLiterals,
  WumpusWorld,
  WumpusWorldState
}
import aima.core.logic.propositional._
import aima.core.search.csp.{BacktrackingSearch, CSP}
import org.specs2.mutable.Specification

import scala.annotation.tailrec
import scala.util.Random

/**
 * Tests of the exercises of chapter 7 (Logical Agents) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises07Spec extends Specification {
  import Exercises07Spec._

  // 7-Logical-Agents/ex_1
  "ch07_ex1: the wumpus KB entails no pit in [2,2] and a wumpus in [1,3], over its 32 worlds" in {
    val (p13, p22, p31) = (Symbol("P13"), Symbol("P22"), Symbol("P31"))
    val (w13, w22, w31) = (Symbol("W13"), Symbol("W22"), Symbol("W31"))
    val atMostOneWumpus = Sentence.conjunction(List(Not(w13 & w22), Not(w13 & w31), Not(w22 & w31)))
    val kb = Sentence.conjunction(
      List(
        p22 | p31,         // breeze in [2,1]
        !w22 & !w31,       // no stench in [2,1]
        w13 | w22,         // stench in [1,2]
        !p13 & !p22,       // no breeze in [1,2]
        atMostOneWumpus
      )
    )
    val worlds = models(List(p13, p22, p31, w13, w22, w31)).filter(m => atMostOneWumpus.isTrueIn(m).contains(true))
    worlds.size must beEqualTo(32)
    worlds.filter(m => kb.isTrueIn(m).contains(true)).forall(m => !m(p22) && m(w13)) must beTrue
    TTEntails(kb, !p22) must beTrue
    TTEntails(kb, w13) must beTrue
    PLResolution(kb, !p22) must beTrue
    PLResolution(kb, w13) must beTrue
  }

  // 7-Logical-Agents/ex_2
  "ch07_ex2: the unicorn is horned and magical, but not provably mythical" in {
    val (mythical, immortal, mammal, horned, magical) =
      (Symbol("Mythical"), Symbol("Immortal"), Symbol("Mammal"), Symbol("Horned"), Symbol("Magical"))
    val kb = Sentence.conjunction(
      List(
        mythical ==> immortal,
        !mythical ==> (!immortal & mammal),
        (immortal | mammal) ==> horned,
        horned ==> magical
      )
    )
    val queries = List[Sentence](mythical, magical, horned)
    queries.map(TTEntails(kb, _)) must beEqualTo(List(false, true, true))
    queries.map(PLResolution(kb, _)) must beEqualTo(queries.map(TTEntails(kb, _)))
  }

  // 7-Logical-Agents/ex_3
  "ch07_ex3: PL-TRUE? on a partial model decides only what every completion agrees on" in {
    val sentences = List[Sentence](a | b, a & b, a ==> b, (a & b) | !c, a | !a, (a | b) & (!a | b) & !b, a <=> b)
    val agreed = sentences.forall { s =>
      partialModels(List(a, b, c)).forall { partial =>
        val completions = models(List(a, b, c).filterNot(partial.contains)).map(_ ++ partial)
        Sentence.plTrue(s, partial).forall(v => completions.forall(m => Sentence.plTrue(s, m).contains(v)))
      }
    }
    agreed must beTrue
    // A | ~A is true in every completion of the empty model, but PL-TRUE? cannot tell
    Sentence.plTrue(a | !a, Map.empty) must beNone
    valid(a | !a) must beTrue
  }

  // 7-Logical-Agents/ex_4
  "ch07_ex4: TT-ENTAILS?, DPLL and model counting agree with PL-RESOLUTION on the twelve claims" in {
    val claims = List(
      entails(falsity, truth),
      entails(truth, falsity),
      entails(a & b, a <=> b),
      entails(a <=> b, a | b),
      entails(a <=> b, !a | b),
      entails((a & b) ==> c, (a ==> c) | (b ==> c)),
      equivalent(c | (!a & !b), (a ==> c) & (b ==> c)),
      entails((a | b) & (!c | !d | e), a | b),
      entails((a | b) & (!c | !d | e), (a | b) & (!d | e)),
      satisfiable((a | b) & !(a ==> b)),
      satisfiable((a <=> b) & (!a | b)),
      sameModelCount
    )
    claims.forall(_._2) must beTrue
    claims.map(_._1) must beEqualTo(List(true, false, true, false, true, true, true, true, false, true, true, true))
  }

  // 7-Logical-Agents/ex_5
  "ch07_ex5: TT-ENTAILS?, DPLL and model counting agree with PL-RESOLUTION on the twelve claims" in {
    val claims = List(
      entails(falsity, truth),
      entails(truth, falsity),
      entails(a & b, a <=> b),
      entails(a <=> b, a | b),
      entails(a <=> b, !a | b),
      entails((a | b) & (!c | !d | e), (a | b | c) & ((b & c & d) ==> e)),
      entails((a | b) & (!c | !d | e), (a | b) & (!d | e)),
      satisfiable((a | b) & !(a ==> b)),
      entails((a & b) ==> c, (a ==> c) | (b ==> c)),
      equivalent(c | (!a & !b), (a ==> c) & (b ==> c)),
      satisfiable((a <=> b) & (!a | b)),
      sameModelCount
    )
    claims.forall(_._2) must beTrue
    claims.map(_._1) must beEqualTo(List(true, false, true, false, true, true, false, true, true, true, true, true))
  }

  // 7-Logical-Agents/ex_9
  "ch07_ex9: counting the models over A, B, C, D by enumeration and by DPLL with blocking clauses" in {
    val vocabulary = List(a, b, c, d)
    val sentences  = List[Sentence](b | c, !a | !b | !c | !d, (a ==> b) & a & !b & c & d)
    val counted    = sentences.map(s => models(vocabulary).count(m => s.isTrueIn(m).contains(true)))
    counted must beEqualTo(List(12, 15, 0))
    sentences.map(s => dpllModelCount(CNF(s), vocabulary)) must beEqualTo(counted)
  }

  // 7-Logical-Agents/ex_11
  "ch07_ex11: every equivalence of the standard table is valid" in {
    val equivalences = List[(Sentence, Sentence)](
      (a & b)         -> (b & a),
      (a | b)         -> (b | a),
      ((a & b) & c)   -> (a & (b & c)),
      ((a | b) | c)   -> (a | (b | c)),
      !(!a)           -> a,
      (a ==> b)       -> (!b ==> !a),
      (a ==> b)       -> (!a | b),
      (a <=> b)       -> ((a ==> b) & (b ==> a)),
      !(a & b)        -> (!a | !b),
      !(a | b)        -> (!a & !b),
      (a & (b | c))   -> ((a & b) | (a & c)),
      (a | (b & c))   -> ((a | b) & (a | c))
    )
    equivalences.forall { case (x, y) => valid(x <=> y) } must beTrue
    valid((a ==> b) <=> (b ==> a)) must beFalse
  }

  // 7-Logical-Agents/ex_12
  "ch07_ex12: validity by truth tables and satisfiability by DPLL classify the smoke and fire sentences" in {
    val sentences = List[Sentence](
      smoke ==> smoke,
      smoke ==> fire,
      (smoke ==> fire) ==> (!smoke ==> !fire),
      smoke | fire | !fire,
      ((smoke & heat) ==> fire) <=> ((smoke ==> fire) | (heat ==> fire)),
      (smoke ==> fire) ==> ((smoke & heat) ==> fire),
      big | dumb | (big ==> dumb)
    )
    sentences.map(classify) must beEqualTo(List("valid", "neither", "neither", "valid", "valid", "valid", "valid"))
  }

  // 7-Logical-Agents/ex_13
  "ch07_ex13: validity by truth tables and satisfiability by DPLL classify the smoke and fire sentences" in {
    val sentences = List[Sentence](
      smoke ==> smoke,
      smoke ==> fire,
      (smoke ==> fire) ==> (!smoke ==> !fire),
      smoke | fire | !fire,
      ((smoke & heat) ==> fire) <=> ((smoke ==> fire) | (heat ==> fire)),
      big | dumb | (big ==> dumb),
      (big & dumb) | !dumb
    )
    sentences.map(classify) must beEqualTo(List("valid", "neither", "neither", "valid", "valid", "valid", "neither"))
  }

  // 7-Logical-Agents/ex_15
  "ch07_ex15: resolution proves ~A & ~B from the clauses of the clausal-form exercise" in {
    PLResolution(clausalFormKB, !a & !b) must beTrue
    TTEntails(clausalFormKB, !a & !b) must beTrue
  }

  // 7-Logical-Agents/ex_20
  "ch07_ex20: every five 3-literal clauses over three symbols are satisfiable, all eight signs are not" in {
    val all: List[Clause] = for {
      x <- List(true, false)
      y <- List(true, false)
      z <- List(true, false)
    } yield Set(Literal(a, x), Literal(b, y), Literal(c, z))
    all.combinations(5).forall(clauses => DPLLSatisfiable.solve(clauses.toSet).isDefined) must beTrue
    all.combinations(7).forall(clauses => DPLLSatisfiable.solve(clauses.toSet).isDefined) must beTrue
    DPLLSatisfiable.solve(all.toSet) must beNone
  }

  // 7-Logical-Agents/ex_21
  "ch07_ex21: resolution proves G from the 2-CNF sentence" in {
    val g  = Symbol("G")
    val kb = (a | b) & (!a | c) & (!b | d) & (!c | g) & (!d | g)
    PLResolution(kb, g) must beTrue
    TTEntails(kb, g) must beTrue
  }

  // 7-Logical-Agents/ex_23
  "ch07_ex23: the Food, Drinks and Party sentence is valid, as CNF and resolution confirm" in {
    val (food, drinks, party) = (Symbol("Food"), Symbol("Drinks"), Symbol("Party"))
    val left                  = (food ==> party) | (drinks ==> party)
    val right                 = (food & drinks) ==> party
    val sentence              = left ==> right
    classify(sentence) must beEqualTo("valid")
    valid(fromClauses(CNF(left)) <=> left) must beTrue
    valid(fromClauses(CNF(right)) <=> right) must beTrue
    PLResolution(food | !food, sentence) must beTrue
  }

  // 7-Logical-Agents/ex_25
  "ch07_ex25: the clausal form of S1-S6 is equivalent to them, and DPLL finds a model of all of them" in {
    valid(fromClauses(CNF(clausalFormKB)) <=> clausalFormKB) must beTrue
    DPLLSatisfiable.satisfyingModel(clausalFormKB).map(completeAndCheck(clausalFormKB)) must beSome(true)
  }

  // 7-Logical-Agents/ex_26
  "ch07_ex26: the clausal form of S1-S6 is equivalent to them, and DPLL finds a model of all of them" in {
    val kb = Sentence.conjunction(
      List(a <=> (c | e), e ==> d, (b & f) ==> !c, e ==> c, c ==> f, c ==> b)
    )
    valid(fromClauses(CNF(kb)) <=> kb) must beTrue
    DPLLSatisfiable.satisfyingModel(kb).map(completeAndCheck(kb)) must beSome(true)
  }

  // 7-Logical-Agents/ex_30
  "ch07_ex30: forward chaining proves Q on the Horn KB, and DPLL finds KB & ~Q unsatisfiable" in {
    val (p, q, l, m) = (Symbol("P"), Symbol("Q"), Symbol("L"), Symbol("M"))
    val clauses = List(
      DefiniteClause(List(p), q),
      DefiniteClause(List(l, m), p),
      DefiniteClause(List(b, l), m),
      DefiniteClause(List(a, p), l),
      DefiniteClause(List(a, b), l),
      DefiniteClause.fact(a),
      DefiniteClause.fact(b)
    )
    PLFCEntails(clauses, q) must beTrue
    DPLLSatisfiable(Sentence.conjunction(clauses.map(_.toSentence)) & !q) must beFalse
  }

  // 7-Logical-Agents/ex_33
  "ch07_ex33: with the successor-state axiom, ~S and a at t entail ~S at t + 1 by resolution" in {
    val (s0, s1, a0, b0) = (Symbol("S_0"), Symbol("S_1"), Symbol("a_0"), Symbol("b_0"))
    val axioms           = (s1 <=> ((s0 & a0) | (!s0 & b0))) & (a0 <=> !b0)
    PLResolution(axioms & !s0 & a0, !s1) must beTrue
    TTEntails(axioms & !s0 & a0, !s1) must beTrue
    PLResolution(axioms & !s0 & b0, !s1) must beFalse
  }

  import Exercises07Partial._

  // 7-Logical-Agents/ex_6
  "ch07_ex6: entailment agrees with the validity of the implication and the unsatisfiability of the negation" in {
    val random = new Random(76L)
    List.fill(60)((randomSentence(random, 2), randomSentence(random, 2))).forall {
      case (x, y) =>
        val entailed = TTEntails(x, y)
        valid(x ==> y) == entailed &&
        !DPLLSatisfiable(x & !y) == entailed &&
        TTEntails(truth, x) == valid(x) &&
        TTEntails(falsity, x) &&
        valid(x <=> y) == (entailed && TTEntails(y, x))
    } must beTrue
  }

  // 7-Logical-Agents/ex_7
  "ch07_ex7: entailment by one conjunct carries to the conjunction, and the other two claims have counterexamples" in {
    val random = new Random(77L)
    List.fill(80)((randomSentence(random, 2), randomSentence(random, 2), randomSentence(random, 2))).forall {
      case (x, y, g) => !(TTEntails(x, g) || TTEntails(y, g)) || TTEntails(x & y, g)
    } must beTrue
    TTEntails(a & b, a & b) && !TTEntails(a, a & b) && !TTEntails(b, a & b) must beTrue
    TTEntails(a | b, a | b) && !TTEntails(a | b, a) && !TTEntails(a | b, b) must beTrue
  }

  // 7-Logical-Agents/ex_8
  "ch07_ex8: the first two claims hold on random sentences, and the third has a counterexample" in {
    val random = new Random(78L)
    List.fill(80)((randomSentence(random, 2), randomSentence(random, 2), randomSentence(random, 2))).forall {
      case (x, y, g) =>
        (!(TTEntails(x, g) || TTEntails(y, g)) || TTEntails(x & y, g)) &&
        (!TTEntails(x, y & g) || (TTEntails(x, y) && TTEntails(x, g)))
    } must beTrue
    TTEntails(a | b, a | b) && !TTEntails(a | b, a) && !TTEntails(a | b, b) must beTrue
  }

  // 7-Logical-Agents/ex_16
  "ch07_ex16: a clause is equivalent to its implicative form" in {
    val List(p1, p2, p3, q, q1, q2) = List("P1", "P2", "P3", "Q", "Q1", "Q2").map(Symbol(_))
    valid((!p1 | !p2 | !p3 | q) <=> ((p1 & p2 & p3) ==> q)) must beTrue
    valid((!p1 | !p2 | q1 | q2) <=> ((p1 & p2) ==> (q1 | q2))) must beTrue
    valid((q1 | q2) <=> (truth ==> (q1 | q2))) must beTrue
    valid((!p1 | !p2) <=> ((p1 & p2) ==> falsity)) must beTrue
  }

  // 7-Logical-Agents/ex_17
  "ch07_ex17: of the candidate sentences only R ==> (E <=> C) says what the reference says" in {
    val List(r, e, c) = List("R", "E", "C").map(Symbol(_))
    val reference  = r ==> (e <=> c)
    val candidates = List((r & e) <=> c, r ==> (e <=> c), r ==> ((c ==> e) | !e))
    candidates.map(s => valid(s <=> reference)) must beEqualTo(List(false, true, false))
    valid(candidates(2)) must beTrue
  }

  // 7-Logical-Agents/ex_18
  "ch07_ex18: the implication chain of 5 variables has 6 solutions, all found by backtracking" in {
    implicationChain(5) must beTrue
  }

  // 7-Logical-Agents/ex_19
  "ch07_ex19: the implication chain of 4 variables has 5 solutions, all found by backtracking" in {
    implicationChain(4) must beTrue
  }

  // 7-Logical-Agents/ex_24
  "ch07_ex24: the DNF of a sentence is equivalent to it, and its satisfiability is that of DPLL" in {
    val random = new Random(724L)
    List.fill(40)(randomSentence(random, 3)).forall { s =>
      val terms = dnf(s, positive = true)
      valid(fromTerms(terms) <=> s) && dnfModel(terms).isDefined == DPLLSatisfiable(s)
    } must beTrue
    val cyclic = (a ==> b) & (b ==> c) & (c ==> !a)
    val model  = dnfModel(dnf(cyclic, positive = true))
    model.flatMap(_.get(a)) must beSome(false)
    DPLLSatisfiable(cyclic) must beTrue
  }

  // 7-Logical-Agents/ex_27
  "ch07_ex27: random 4-CNF sentences are satisfiable at least as often as 3-CNF ones with the same n and m" in {
    val random  = new Random(727L)
    val symbols = (0 until 6).toList.map(i => Symbol(s"X$i"))
    def randomCnf(k: Int): Set[Clause] =
      List.fill(30)(random.shuffle(symbols).take(k).map(s => Literal(s, random.nextBoolean())).toSet).toSet
    def fraction(k: Int): Double = List.fill(30)(DPLLSatisfiable.solve(randomCnf(k)).isDefined).count(b => b) / 30.0
    val (f3, f4) = (fraction(3), fraction(4))
    f4 must beGreaterThanOrEqualTo(f3)
    f4 must beGreaterThan(0.5)
  }

  // 7-Logical-Agents/ex_28
  "ch07_ex28: the k-of-n encoding has C(n, k) models, and DPLL proves the squares of a small board safe" in {
    List((1, 3), (2, 4), (2, 5), (3, 5)).forall {
      case (k, n) =>
        val xs = (0 until n).toList.map(i => Symbol(s"X$i"))
        val binomial = (1 to k).foldLeft(1L)((acc, i) => acc * (n - k + i) / i)
        val clauses = exactlyK(k, xs)
        clauses.nonEmpty && models(xs).count(m => clauses.forall(_.exists(l => m(l.symbol) == l.positive))) == binomial
    } must beTrue
    // a 2 x 3 board where [1,1] and [1,2] were probed safe and each shows 1
    val List(x11, x12, x13, x21, x22, x23) = List("X11", "X12", "X13", "X21", "X22", "X23").map(Symbol(_))
    val kb: Set[Clause] = Set(Set(Literal(x11, positive = false)), Set(Literal(x12, positive = false))) ++
      exactlyK(1, List(x21, x22)) ++ exactlyK(1, List(x13, x21, x22, x23))
    DPLLSatisfiable.solve(kb + Set(Literal(x13))) must beNone
    DPLLSatisfiable.solve(kb + Set(Literal(x23))) must beNone
    DPLLSatisfiable.solve(kb + Set(Literal(x21))) must beSome
    DPLLSatisfiable.solve(kb + Set(Literal(x21, positive = false))) must beSome
  }

  // 7-Logical-Agents/ex_35
  "ch07_ex35: a 1-CNF belief state is sound, misses P31 in figure 7.2, and with B and S is complete" in {
    import Exercises07Wumpus._
    import WumpusKB.{pit, wumpus}
    // the world of figure 7.2: [2,1] is breezy, [1,2] is not, so only the full KB knows P31
    val figure72 = WumpusCave(grid, Room(1, 3), Set(Room(3, 1), Room(3, 3), Room(4, 4)), Room(2, 3))
    val beliefs = List(false, true).map { extra =>
      val trace  = runAgent(figure72, extra, 50)
      val states = trace.map(_._2)
      val state  = states.find(_.observations.keySet == Set(Room(1, 1), Room(2, 1), Room(1, 2))).get
      (fullKB(state).get(pit(Room(3, 1))), fullKB(state).get(wumpus(Room(1, 3))), state.belief)
    }
    beliefs.map(b => (b._1, b._2)) must_== List((Some(true), Some(true)), (Some(true), Some(true)))
    beliefs(0)._3.get(pit(Room(3, 1))) must beNone
    beliefs(0)._3.get(wumpus(Room(1, 3))) must beSome(true)
    beliefs(1)._3.get(pit(Room(3, 1))) must beSome(true)
    // on random caves the 1-CNF belief state is sound, and with B and S it is complete
    val pitsAndWumpus = grid.rooms.flatMap(r => List(pit(r), wumpus(r))).toSet
    val checks = List(false, true).map { extra =>
      (0 until 80).toList.flatMap { seed =>
        val trace = runAgent(WumpusCave.random(grid, new Random(seed.toLong)), extra, 200)
        trace.zip(trace.tail).map {
          case ((before, known), (after, state)) =>
            val full   = fullKB(state)
            val belief = state.belief.filter { case (k, _) => pitsAndWumpus(k) }
            val square = after.agent
            val entersUnsafe = square != before.agent &&
              (fullKB(known).get(pit(square)).contains(true) || fullKB(known).get(wumpus(square)).contains(true))
            (belief.forall { case (k, v) => full.get(k).contains(v) }, belief == full, entersUnsafe)
        }
      }
    }
    checks.flatten.forall(_._1) must beTrue
    checks(1).forall(_._2) must beTrue
    val unsafeEntries = checks.map(_.count(_._3))
    // only the agent without the extra symbols walks into squares the full KB proves unsafe
    unsafeEntries(1) must_== 0
    unsafeEntries(0) must beGreaterThan(0)
  }
}

object Exercises07Spec {
  val a: Symbol = Symbol("A")
  val b: Symbol = Symbol("B")
  val c: Symbol = Symbol("C")
  val d: Symbol = Symbol("D")
  val e: Symbol = Symbol("E")
  val f: Symbol = Symbol("F")
  val (smoke, fire, heat, big, dumb) =
    (Symbol("Smoke"), Symbol("Fire"), Symbol("Heat"), Symbol("Big"), Symbol("Dumb"))

  /** True and False, as sentences over the symbol A. */
  val truth: Sentence   = a | !a
  val falsity: Sentence = a & !a

  /** The sentences S1-S6 of the clausal-form exercise (7.25). */
  val clausalFormKB: Sentence =
    Sentence.conjunction(List(a <=> (b | e), e ==> d, (c & f) ==> !b, e ==> b, b ==> f, b ==> c))

  /** All the complete models of the symbols. */
  def models(symbols: List[Symbol]): List[Model] =
    symbols.foldLeft(List(Map.empty[Symbol, Boolean])) { (partial, s) =>
      for { m <- partial; v <- List(true, false) } yield m.updated(s, v)
    }

  /** All the partial models of the symbols: each symbol true, false or unassigned. */
  def partialModels(symbols: List[Symbol]): List[Model] =
    symbols.foldLeft(List(Map.empty[Symbol, Boolean])) { (partial, s) =>
      partial.flatMap(m => List(m, m.updated(s, true), m.updated(s, false)))
    }

  def valid(s: Sentence): Boolean = TTEntails(truth, s)

  def classify(s: Sentence): String =
    if (valid(s)) { if (DPLLSatisfiable(s)) "valid" else "inconsistent" }
    else if (DPLLSatisfiable(s)) "neither"
    else "unsatisfiable"

  /** The verdict of truth tables and whether resolution agrees with it. */
  def entails(kb: Sentence, alpha: Sentence): (Boolean, Boolean) = {
    val verdict = TTEntails(kb, alpha)
    (verdict, PLResolution(kb, alpha) == verdict && DPLLSatisfiable.entails(kb, alpha) == verdict)
  }

  def equivalent(x: Sentence, y: Sentence): (Boolean, Boolean) = {
    val (xy, agreeXY) = entails(x, y)
    val (yx, agreeYX) = entails(y, x)
    (xy && yx, agreeXY && agreeYX)
  }

  /** Satisfiability by DPLL; resolution agrees when it does not derive a contradiction from the sentence. */
  def satisfiable(s: Sentence): (Boolean, Boolean) = {
    val verdict = DPLLSatisfiable(s)
    (verdict, PLResolution(s, falsity) != verdict && TTEntails(s, falsity) != verdict)
  }

  /** (A <=> B) <=> C has as many models as A <=> B over A, B, C. */
  val sameModelCount: (Boolean, Boolean) = {
    def count(s: Sentence): Int = models(List(a, b, c)).count(m => s.isTrueIn(m).contains(true))
    val verdict                 = count((a <=> b) <=> c) == count(a <=> b)
    (verdict, verdict == (dpllModelCount(CNF((a <=> b) <=> c), List(a, b, c)) == dpllModelCount(CNF(a <=> b), List(a, b, c))))
  }

  /** The number of models over the vocabulary, by DPLL with a blocking clause for each model found. */
  def dpllModelCount(clauses: Set[Clause], vocabulary: List[Symbol]): Int = {
    @scala.annotation.tailrec
    def loop(current: Set[Clause], count: Int): Int =
      DPLLSatisfiable.dpll(current, vocabulary, Map.empty) match {
        case None => count
        case Some(model) =>
          val assigned = vocabulary.filter(model.contains)
          val block    = assigned.map(s => Literal(s, !model(s))).toSet
          if (block.isEmpty) count + (1 << vocabulary.size)
          else loop(current + block, count + (1 << (vocabulary.size - assigned.size)))
      }
    loop(clauses, 0)
  }

  /** The conjunction of the clauses, each as the disjunction of its literals. */
  def fromClauses(clauses: Set[Clause]): Sentence =
    Sentence.conjunction(clauses.toList.map { clause =>
      Sentence.disjunction(clause.toList.map(l => if (l.positive) l.symbol else Not(l.symbol)))
    })

  /** Whether the model, completed with false for the symbols it leaves out, satisfies the sentence. */
  def completeAndCheck(s: Sentence)(model: Model): Boolean =
    s.isTrueIn(s.symbols.map(sym => sym -> model.getOrElse(sym, false)).toMap ++ model).contains(true)
}

/** The sentences and the algorithms of the exercises of chapter 7 that the library does not have. */
object Exercises07Partial {
  import Exercises07Spec.{a, b, c, models}

  /** A random sentence over A, B and C with connectives nested to the given depth. */
  def randomSentence(random: Random, depth: Int): Sentence =
    if (depth == 0 || random.nextDouble() < 0.25) {
      val s = List(a, b, c)(random.nextInt(3))
      if (random.nextBoolean()) s else Not(s)
    } else {
      val (x, y) = (randomSentence(random, depth - 1), randomSentence(random, depth - 1))
      random.nextInt(5) match {
        case 0 => And(x, y)
        case 1 => Or(x, y)
        case 2 => Implies(x, y)
        case 3 => Iff(x, y)
        case _ => Not(x)
      }
    }

  /** The implication chain X1 ==> X2 ==> ... ==> Xn as a CSP: its models are those of the sentence, n + 1 of them. */
  def implicationChain(n: Int): Boolean = {
    val xs       = (1 to n).toList.map(i => s"X$i")
    val sentence = Sentence.conjunction(xs.zip(xs.drop(1)).map { case (x, y) => !Symbol(x) | Symbol(y) })
    val sols     = models(xs.map(Symbol(_))).filter(m => sentence.isTrueIn(m).contains(true)).map(m => xs.map(x => m(Symbol(x))))
    val csp = CSP[String, Boolean](
      xs,
      xs.map(x => x -> List(false, true)).toMap,
      xs.indices.map(i => xs(i) -> List(i - 1, i + 1).filter(j => j >= 0 && j < n).map(xs)).toMap,
      (p, u, q, v) => if (p.drop(1).toInt < q.drop(1).toInt) !u || v else !v || u
    )
    val found = Exercises06Partial.allSolutions(csp).map(s => xs.map(s))
    val one   = BacktrackingSearch(csp)
    sols.size == n + 1 && found.map(_.mkString).sorted == sols.map(_.mkString).sorted &&
    one.exists(o => sols.contains(xs.map(o)))
  }

  /** The disjunctive normal form, as a set of terms, each a set of literals. */
  def dnf(s: Sentence, positive: Boolean): Set[Set[Literal]] = {
    def product(xs: Set[Set[Literal]], ys: Set[Set[Literal]]): Set[Set[Literal]] = for { x <- xs; y <- ys } yield x ++ y
    s match {
      case p: Symbol     => Set(Set(Literal(p, positive)))
      case Not(x)        => dnf(x, !positive)
      case And(x, y)     => if (positive) product(dnf(x, true), dnf(y, true)) else dnf(x, false) ++ dnf(y, false)
      case Or(x, y)      => if (positive) dnf(x, true) ++ dnf(y, true) else product(dnf(x, false), dnf(y, false))
      case Implies(x, y) => dnf(Or(Not(x), y), positive)
      case Iff(x, y) =>
        if (positive) dnf(Or(And(x, y), And(Not(x), Not(y))), positive = true)
        else dnf(Or(And(x, Not(y)), And(Not(x), y)), positive = true)
    }
  }

  def fromTerms(terms: Set[Set[Literal]]): Sentence =
    Sentence.disjunction(terms.toList.map { term =>
      Sentence.conjunction(term.toList.map(l => if (l.positive) l.symbol else Not(l.symbol)))
    })

  /** A model of the DNF: the literals of a term without a symbol and its negation. */
  def dnfModel(terms: Set[Set[Literal]]): Option[Model] =
    terms.find(t => !t.exists(l => t.contains(l.negated))).map(_.map(l => l.symbol -> l.positive).toMap)

  /** The clauses true exactly when k of the symbols are: at least k of any n - k + 1, at most k of any k + 1. */
  def exactlyK(k: Int, xs: List[Symbol]): Set[Clause] = {
    val atLeast = xs.combinations(xs.size - k + 1).map(_.map(Literal(_)).toSet)
    val atMost  = xs.combinations(k + 1).map(_.map(x => Literal(x, positive = false)).toSet)
    (atLeast ++ atMost).filter(_.nonEmpty).toSet
  }
}

/** The runs of the 1-CNF wumpus agent of exercise 7.35. */
object Exercises07Wumpus {
  import WumpusKB._

  val grid: Grid = Grid(4, 4)

  /** The states of the world and of the agent after each action of a run in the cave, from the start until the
    * agent dies or climbs out.
    */
  def runAgent(cave: WumpusCave, extraSymbols: Boolean, steps: Int): List[(WumpusWorldState, OneCNFWumpusState)] =
    runProgram(new OneCNFWumpusAgentProgram(grid, extraSymbols), cave, steps)

  /** The same for any program of the 1-CNF agent. */
  def runProgram(
      program: OneCNFWumpusAgentProgram,
      cave: WumpusCave,
      steps: Int
  ): List[(WumpusWorldState, OneCNFWumpusState)] = {
    @tailrec def loop(
        world: WumpusWorldState,
        state: OneCNFWumpusState,
        trace: List[(WumpusWorldState, OneCNFWumpusState)],
        n: Int
    ): List[(WumpusWorldState, OneCNFWumpusState)] =
      if (n == 0 || !world.agentAlive || world.climbedOut) trace.reverse
      else {
        val (action, next) = program.agentFunction(WumpusWorld.percept(world), state)
        val after          = WumpusWorld.execute(world, action)
        loop(after, next, (after, next) :: trace, n - 1)
      }
    val start = WumpusWorldState(cave)
    loop(start, program.initialState, List((start, program.initialState)), steps)
  }

  /** What the whole history of percepts entails: the literals over the pits and the wumpus. */
  def fullKB(state: OneCNFWumpusState): WumpusLiterals.Literals =
    WumpusLiterals
      .entailed(grid, state.observations.toList.flatMap {
        case (r, (b, s)) => List(breeze(r) -> b, stench(r) -> s, pit(r) -> false, wumpus(r) -> false)
      }.toMap)
      .get
}
