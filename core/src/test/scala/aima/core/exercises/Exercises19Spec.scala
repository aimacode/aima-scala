package aima.core.exercises

import aima.core.learning.knowledge.{Constant, FOILKnowledgeBase, HornClause, Literal, Substitution, Variable}
import aima.core.logic.fol.{
  AtomicSentence,
  CNFConverter,
  FOLLiteral,
  FOLResolution,
  ForAll,
  Predicate,
  Constant => FOLConstant,
  Variable => FOLVariable
}
import org.specs2.mutable.Specification

/**
 * Tests of the exercises of chapter 19 (Knowledge in Learning) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises19Spec extends Specification {

  // 19-Knowledge-In-Learning/ex_1
  "ch19_ex1: from the determination of language by nationality, resolution derives that Fernando speaks Portuguese" in {
    val (x, y, n, l) = (FOLVariable("x"), FOLVariable("y"), FOLVariable("n"), FOLVariable("l"))
    def atom(name: String, args: aima.core.logic.fol.Term*): AtomicSentence = AtomicSentence(Predicate(name, args.toList))
    val (fernando, other, brazil, portuguese) =
      (FOLConstant("Fernando"), FOLConstant("Other"), FOLConstant("Brazil"), FOLConstant("Portuguese"))
    val determination = ForAll(x, ForAll(y, ForAll(n, ForAll(l,
      (atom("Nationality", x, n) & atom("Nationality", y, n) & atom("Language", x, l)) ==> atom("Language", y, l)))))
    val clauses = CNFConverter(
      List(determination, atom("Nationality", fernando, brazil), atom("Nationality", other, brazil), atom("Language", other, portuguese))
    )
    FOLResolution(clauses, List(Predicate("Language", List(fernando, portuguese)))) must beTrue
    FOLResolution(clauses, List(Predicate("Language", List(fernando, brazil)))) must beFalse
    // as in the community answer: Fernando speaks Portuguese, S is the Skolem constant of the negated conclusion, and the
    // refutation takes four binary resolution steps
    val sk = FOLConstant("S")
    def lit(name: String, args: aima.core.logic.fol.Term*)(positive: Boolean): FOLLiteral = FOLLiteral(Predicate(name, args.toList), positive)
    val rule  = CNFConverter(determination).head
    val withS = CNFConverter(List(determination, atom("Nationality", fernando, brazil), atom("Language", fernando, portuguese),
      atom("Nationality", sk, brazil)))
    FOLResolution(withS, List(Predicate("Language", List(sk, portuguese)))) must beTrue
    FOLResolution(withS, List(Predicate("Language", List(sk, FOLConstant("Spanish"))))) must beFalse
    val step1 = FOLResolution.resolvents(List(lit("Language", sk, portuguese)(false)), rule, "1")
    step1.map(FOLResolution.canonical) must beEqualTo(List(FOLResolution.canonical(
      List(lit("Nationality", x, n)(false), lit("Nationality", sk, n)(false), lit("Language", x, portuguese)(false)))))
    val step2 = FOLResolution.resolvents(step1.head, List(lit("Nationality", sk, brazil)(true)), "2")
    val second = List(lit("Nationality", x, brazil)(false), lit("Language", x, portuguese)(false))
    step2.map(FOLResolution.canonical) must contain(FOLResolution.canonical(second))
    val step3 = FOLResolution.resolvents(second, List(lit("Nationality", fernando, brazil)(true)), "3")
    step3 must beEqualTo(List(List(lit("Language", fernando, portuguese)(false))))
    FOLResolution.resolvents(step3.head, List(lit("Language", fernando, portuguese)(true)), "4") must beEqualTo(List(Nil))
  }

  // 19-Knowledge-In-Learning/ex_8
  "ch19_ex8: FOIL learns Ancestor clauses that cover every ancestor pair of a family and no other pair" in {
    val parents = List(
      "Elizabeth" -> "Anne", "Elizabeth" -> "Andrew", "Philip" -> "Anne", "Philip" -> "Andrew",
      "Anne" -> "Peter", "Anne" -> "Zara", "Mark" -> "Peter", "Mark" -> "Zara",
      "Andrew" -> "Beatrice", "Andrew" -> "Eugenie", "Sarah" -> "Beatrice", "Sarah" -> "Eugenie"
    )
    val people = parents.flatMap { case (a, b) => List(a, b) }.distinct
    val kb     = FOILKnowledgeBase(parents.map { case (a, b) => Literal("Parent", List(Constant(a), Constant(b))) })
    def closure(pairs: Set[(String, String)]): Set[(String, String)] = {
      val next = pairs ++ pairs.flatMap { case (a, b) => parents.collect { case (c, d) if b == c => (a, d) } }
      if (next == pairs) pairs else closure(next)
    }
    val ancestors = closure(parents.toSet)
    val (x, y)    = (Variable("x"), Variable("y"))
    def binding(pair: (String, String)): Substitution = Map(x -> Constant(pair._1), y -> Constant(pair._2))
    val all       = for { a <- people; b <- people if a != b } yield (a, b)
    val positive  = all.filter(ancestors.contains).map(binding)
    val negative  = all.filterNot(ancestors.contains).map(binding)
    val (clauses, _) = kb.foil(positive, negative, Literal("Ancestor", List(x, y)))
    clauses must not(beEmpty)

    // the pairs the clauses derive, until a fixed point, since a clause may use Ancestor itself
    def covers(current: FOILKnowledgeBase, clause: HornClause, pair: (String, String)): Boolean =
      clause.body.foldLeft(List(binding(pair)))((examples, literal) => examples.flatMap(current.extendExample(_, literal))).nonEmpty
    def derive(derived: Set[(String, String)]): Set[(String, String)] = {
      val current = derived.foldLeft(kb) { case (k, (a, b)) => k.tell(Literal("Ancestor", List(Constant(a), Constant(b)))) }
      val next    = derived ++ all.filter(pair => clauses.exists(covers(current, _, pair)))
      if (next == derived) derived else derive(next)
    }
    derive(Set.empty) must beEqualTo(ancestors)
    // as in the community answer, with the pairs of a person and himself among the negative ones: 20 positive and 80
    // negative pairs, Parent(x, y) first (gain 27.86); in the second clause four literals tie at 7.00, and after
    // Parent(x, z) the gain prefers Parent(z, w) (25.36) to Parent(z, y) (20.68)
    val pairs     = for { a <- people; b <- people } yield (a, b)
    val answerPos = pairs.filter(ancestors.contains).map(binding)
    val answerNeg = pairs.filterNot(ancestors.contains).map(binding)
    (people.size, answerPos.size, answerNeg.size) must beEqualTo((10, 20, 80))
    val (answerClauses, _) = kb.foil(answerPos, answerNeg, Literal("Ancestor", List(x, y)))
    answerClauses.head must beEqualTo(HornClause(Literal("Ancestor", List(x, y)), List(Literal("Parent", List(x, y)))))
    // the tie of the second clause is broken in the order in which the new literals are generated: the answer generates
    // Ancestor before Parent and gets Ancestor(x, y) <= Ancestor(x, z) & Ancestor(z, w) & Ancestor(u, y), the library
    // generates Parent first and gets the same clause with Parent; the variables are the same, renamed in order
    val fresh = answerClauses(1).body.flatMap(_.args).filterNot(t => t == x || t == y).distinct
    val rename: Map[aima.core.learning.knowledge.Term, aima.core.learning.knowledge.Term] =
      fresh.zip(List("z", "w", "u").map(Variable(_))).toMap
    answerClauses(1).body.map(l => Literal(l.predicate, l.args.map(a => rename.getOrElse(a, a)))) must beEqualTo(List(
      Literal("Parent", List(x, Variable("z"))), Literal("Parent", List(Variable("z"), Variable("w"))),
      Literal("Parent", List(Variable("u"), y))
    ))
    val (z, w) = (Variable("z"), Variable("w"))
    def log2(v: Double): Double = math.log(v) / math.log(2)
    kb.gain(Literal("Parent", List(x, y)), answerPos, answerNeg) must beCloseTo(12 * -log2(0.2), 1e-9)
    kb.gain(Literal("Parent", List(x, z)), answerPos, answerNeg) must beCloseTo(14.7393, 14.7393 * 1e-4)
    val told  = parents.foldLeft(kb) { case (k, (a, b)) => k.tell(Literal("Ancestor", List(Constant(a), Constant(b)))) }
    val grand = pairs.filter(pair => ancestors.contains(pair) && !parents.contains(pair)).map(binding)
    List(Literal("Parent", List(x, z)), Literal("Parent", List(z, y)), Literal("Ancestor", List(x, z)), Literal("Ancestor", List(z, y)))
      .forall(l => math.abs(told.gain(l, grand, answerNeg) - 6.9963) < 6.9963 * 1e-4) must beTrue
    val parentXZ = Literal("Parent", List(x, z))
    val (extPos, extNeg) = (grand.flatMap(told.extendExample(_, parentXZ)), answerNeg.flatMap(told.extendExample(_, parentXZ)))
    told.gain(Literal("Parent", List(z, y)), extPos, extNeg) must beCloseTo(8 * log2(6), 1e-9)
    told.gain(Literal("Parent", List(z, w)), extPos, extNeg) must beCloseTo(16 * (log2(6) - 1), 1e-9)
  }

  // 19-Knowledge-In-Learning/ex_5
  "ch19_ex5: the given resolvents come from the chosen clauses C1 and C2" in {
    def lit(name: String, args: List[aima.core.logic.fol.Term], positive: Boolean = true): FOLLiteral =
      FOLLiteral(Predicate(name, args), positive)
    val List(x, y, z, w, u, v) = List("x", "y", "z", "w", "u", "v").map(FOLVariable(_))
    val (a, b)                 = (FOLConstant("A"), FOLConstant("B"))
    def f(t: aima.core.logic.fol.Term): aima.core.logic.fol.Term = aima.core.logic.fol.Function("F", List(t))
    def resolvesTo(c1: List[FOLLiteral], c2: List[FOLLiteral], c: List[FOLLiteral]): Boolean =
      FOLResolution.resolvents(c1, c2, "1").map(FOLResolution.canonical).contains(FOLResolution.canonical(c))
    resolvesTo(List(lit("P", List(a, b)), lit("R", List(z))), List(lit("R", List(w), positive = false)), List(lit("P", List(a, b)))) must
      beTrue
    resolvesTo(List(lit("Q", List(a, b))), List(lit("Q", List(x, y), positive = false), lit("P", List(x, y))), List(lit("P", List(a, b)))) must
      beTrue
    resolvesTo(
      List(lit("P", List(x, y), positive = false), lit("Q", List(x, f(y)))),
      List(lit("Q", List(u, v), positive = false), lit("P", List(u, v))),
      List(lit("P", List(x, y), positive = false), lit("P", List(x, f(y))))
    ) must beTrue
    // as in the community answer: a. no C2 exists for C1 = P(x, y) => Q(x, y), since a literal of C1 always survives
    val c1 = List(lit("P", List(x, y), positive = false), lit("Q", List(x, y)))
    List(
      List(lit("P", List(a, b))), List(lit("Q", List(a, b), positive = false)),
      List(lit("Q", List(u, v), positive = false), lit("P", List(u, v))), List(lit("Q", List(a, b)), lit("P", List(a, b))),
      List(lit("P", List(u, v)), lit("Q", List(u, v), positive = false))
    ).forall { c2 =>
      FOLResolution.resolvents(c1, c2, "1").forall { r =>
        r.nonEmpty && FOLResolution.canonical(r) != FOLResolution.canonical(List(lit("P", List(a, b)))) &&
        r.exists(l => (l.atom.name == "Q" && l.positive) || (l.atom.name == "P" && !l.positive))
      }
    } must beTrue
    // with the implication reversed, C2 = Q(A, B) works; b. and c.: one example of each kind
    List(
      (List(lit("Q", List(x, y), positive = false), lit("P", List(x, y))), List(lit("Q", List(a, b))), List(lit("P", List(a, b)))),
      (List(lit("Q", List(z), positive = false), lit("P", List(a, b))), List(lit("Q", List(w))), List(lit("P", List(a, b)))),
      (List(lit("P", List(a, b)), lit("Q", List(z))), List(lit("Q", List(w), positive = false)), List(lit("P", List(a, b)))),
      (List(lit("Q", List(z), positive = false), lit("P", List(a, b))), List(lit("Q", List(w)), lit("P", List(a, b))),
        List(lit("P", List(a, b)))),
      (List(lit("P", List(x, y), positive = false), lit("Q", List(x, y))),
        List(lit("Q", List(u, v), positive = false), lit("P", List(u, f(v)))),
        List(lit("P", List(x, y), positive = false), lit("P", List(x, f(y))))),
      (List(lit("P", List(x, y), positive = false), lit("Q", List(x, f(y)))),
        List(lit("Q", List(u, v), positive = false), lit("P", List(u, v))),
        List(lit("P", List(x, y), positive = false), lit("P", List(x, f(y))))),
      (List(lit("P", List(x, y), positive = false), lit("Q", List(z), positive = false), lit("P", List(x, f(y)))),
        List(lit("Q", List(w))), List(lit("P", List(x, y), positive = false), lit("P", List(x, f(y)))))
    ).forall { case (one, two, result) => resolvesTo(one, two, result) } must beTrue
  }

  // 19-Knowledge-In-Learning/ex_7
  "ch19_ex7: a binary predicate and five variables of the clause give 35 new literals" in {
    val kb      = FOILKnowledgeBase(List(Literal("P", List(Constant("A"), Constant("B")))))
    val head    = Literal("Target", List("a", "b", "c", "d", "e").map(Variable(_)))
    val literals = kb.newLiterals(HornClause(head, Nil))
    literals.size must beEqualTo(35)
    literals.forall(_.args.exists(t => head.args.contains(t))) must beTrue
    // as in the community answer: the sum over k < r of C(r, k) n^(r-k) B_k, with B_k the Bell numbers
    val bell = List(1, 1, 2, 5)
    def choose(r: Int, k: Int): Int = (1 to k).foldLeft(1)((acc, i) => acc * (r - k + i) / i)
    def count(n: Int, r: Int): Int  = (0 until r).map(k => choose(r, k) * math.pow(n.toDouble, (r - k).toDouble).toInt * bell(k)).sum
    (count(5, 2), count(5, 3)) must beEqualTo((35, 230))
  }
}
