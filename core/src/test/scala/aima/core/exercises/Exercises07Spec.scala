package aima.core.exercises

import aima.core.logic.propositional._
import org.specs2.mutable.Specification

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
