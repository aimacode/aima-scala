package aima.core.exercises

import aima.core.logic.fol._
import aima.core.logic.fol.FOLResolution.FOLClause
import org.specs2.mutable.Specification

/**
 * Tests of the exercises of chapter 9 (Inference in First-Order Logic) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises09Spec extends Specification {
  import Exercises09Spec._

  /** Whenever the unifier exists, it makes the two atoms identical; UNIFY and the Martelli-Montanari one agree. */
  def unifies(x: Predicate, y: Predicate): Option[Boolean] = {
    val theta = Unify(x, y)
    if (theta.isDefined != UnifyMM(x, y).isDefined) Some(false)
    else theta.map(t => Subst.atom(t, x) == Subst.atom(t, y))
  }

  // 9-Inference-In-First-Order-Logic/ex_4
  "ch09_ex4: the most general unifiers of the four pairs, with the occurs check failing on the last" in {
    unifies(atom("P", A, B, B), atom("P", x, y, z)) must beSome(true)
    unifies(atom("Q", y, g(A, B)), atom("Q", g(x, x), y)) must beNone
    unifies(atom("Older", father(y), y), atom("Older", father(x), Constant("John"))) must beSome(true)
    unifies(atom("Knows", father(y), y), atom("Knows", x, x)) must beNone
    Unify(atom("P", A, B, B), atom("P", x, y, z)).map(t => List(x, y, z).map(Subst.term(t, _))) must
      beSome(List[Term](A, B, B))
  }

  // 9-Inference-In-First-Order-Logic/ex_5
  "ch09_ex5: the most general unifiers of the four pairs, with the occurs check failing on the last" in {
    unifies(atom("P", A, A, B), atom("P", x, y, z)) must beSome(true)
    unifies(atom("Q", y, g(A, B)), atom("Q", g(x, x), y)) must beNone
    unifies(atom("Older", father(y), y), atom("Older", father(x), Constant("Jerry"))) must beSome(true)
    unifies(atom("Knows", father(y), y), atom("Knows", x, x)) must beNone
    Unify(atom("Older", father(y), y), atom("Older", father(x), Constant("Jerry")))
      .map(t => List(x, y).map(Subst.term(t, _))) must beSome(List[Term](Constant("Jerry"), Constant("Jerry")))
  }

  // 9-Inference-In-First-Order-Logic/ex_9
  "ch09_ex9: forward chaining infers P(B) and not Q(A), while depth-first backward chaining on P(B) never ends" in {
    val kb = List(
      DefiniteClause(List(atom("P", f(x))), atom("P", x)),
      DefiniteClause(List(atom("Q", x)), atom("P", f(x))),
      DefiniteClause.fact(atom("P", A)),
      DefiniteClause.fact(atom("Q", B))
    )
    FOLFCAsk(kb, atom("P", B)) must beSome
    FOLFCAsk(kb, atom("Q", A)) must beNone
    boundedBC(kb, List(atom("P", B)), Map.empty, 0, 200).isLeft must beTrue
    // trying the second rule first, backward chaining proves P(B)
    FOLBCAsk(List(kb(1), kb(0), kb(2), kb(3)), atom("P", B)).headOption must beSome
  }

  // 9-Inference-In-First-Order-Logic/ex_17
  "ch09_ex17: backward chaining proves Criminal(x) with x = West, as forward chaining does" in {
    val West  = Constant("West")
    val query = atom("Criminal", x)
    FOLBCAsk(crimeKB, query).headOption.map(Subst.term(_, x)) must beSome(West: Term)
    FOLFCAsk(crimeKB, query).map(Subst.term(_, x)) must beSome(West: Term)
  }

  // 9-Inference-In-First-Order-Logic/ex_18
  "ch09_ex18: the member predicate answers A = 2, 1, 3 for P(A, [2,1,3]) and A = 2 for P(2, [1,A,3])" in {
    val a = Variable("A")
    FOLBCAsk(member, atom("P", a, list(2, 1, 3))).map(Subst.term(_, a)).toList must beEqualTo(numbers(2, 1, 3))
    FOLBCAsk(member, atom("P", number(2), Append.list(number(1), a, number(3)))).map(Subst.term(_, a)).toList must
      beEqualTo(numbers(2))
  }

  // 9-Inference-In-First-Order-Logic/ex_19
  "ch09_ex19: the member predicate answers A = 1, 2, 3 for P(A, [1,2,3]) and A = 2 for P(2, [1,A,3])" in {
    val a = Variable("A")
    FOLBCAsk(member, atom("P", a, list(1, 2, 3))).map(Subst.term(_, a)).toList must beEqualTo(numbers(1, 2, 3))
    FOLBCAsk(member, atom("P", number(2), Append.list(number(1), a, number(3)))).map(Subst.term(_, a)).toList must
      beEqualTo(numbers(2))
  }

  // 9-Inference-In-First-Order-Logic/ex_24
  "ch09_ex24: the clauses of the barber sentence resolve to the empty clause" in {
    val (p, q) = (Variable("p"), Variable("q"))
    val barber = Exists(p, ForAll(q, AtomicSentence(atom("S", p, q)) <=> !AtomicSentence(atom("S", q, q))))
    refutable(CNFConverter(barber)) must beTrue
    // without the biconditional the sentence is satisfiable
    refutable(CNFConverter(Exists(p, ForAll(q, AtomicSentence(atom("S", p, q)) ==> !AtomicSentence(atom("S", q, q)))))) must
      beFalse
  }

  // 9-Inference-In-First-Order-Logic/ex_27
  "ch09_ex27: the head of a horse is the head of an animal, by resolution" in {
    refutable(CNFConverter(headOf("Horse"))) must beTrue
  }

  // 9-Inference-In-First-Order-Logic/ex_28
  "ch09_ex28: the head of a sheep is the head of an animal, by resolution" in {
    refutable(CNFConverter(headOf("Sheep"))) must beTrue
  }

  // 9-Inference-In-First-Order-Logic/ex_7
  "ch09_ex7: forward chaining on the horse domain derives that Bluebeard is a mammal and Charlie a horse" in {
    val (bluebeard, charlie) = (Constant("Bluebeard"), Constant("Charlie"))
    def parentOf(t: Term): Term = Function("ParentOf", List(t))
    val kb = List(
      DefiniteClause(List(atom("Horse", x)), atom("Mammal", x)),
      DefiniteClause(List(atom("Cow", x)), atom("Mammal", x)),
      DefiniteClause(List(atom("Pig", x)), atom("Mammal", x)),
      DefiniteClause(List(atom("Offspring", x, y), atom("Horse", y)), atom("Horse", x)),
      DefiniteClause.fact(atom("Horse", bluebeard)),
      DefiniteClause.fact(atom("Parent", bluebeard, charlie)),
      DefiniteClause(List(atom("Offspring", x, y)), atom("Parent", y, x)),
      DefiniteClause(List(atom("Parent", x, y)), atom("Offspring", y, x)),
      // every mammal has a parent, by a Skolem function
      DefiniteClause(List(atom("Mammal", x)), atom("Parent", parentOf(x), x))
    )
    FOLFCAsk(kb, atom("Mammal", bluebeard)) must beSome
    FOLFCAsk(kb, atom("Horse", charlie)) must beSome
    FOLFCAsk(kb, atom("Mammal", charlie)) must beSome
    FOLFCAsk(kb, atom("Cow", charlie)) must beNone
  }

  // 9-Inference-In-First-Order-Logic/ex_8
  "ch09_ex8: the occurs check and the Skolem functions block the unsound inference of P(q, q)" in {
    val q = Variable("q")
    Unify(atom("P", x, f(x)), atom("P", q, q)) must beNone
    val premise = ForAll(x, Exists(y, AtomicSentence(atom("P", x, y))))
    CNFConverter(premise).flatten.flatMap(_.atom.args).exists {
      case Function(_, List(_: Variable)) => true
      case _                              => false
    } must beTrue
    val negated = !Exists(q, AtomicSentence(atom("P", q, q)))
    refutable(CNFConverter(List(premise, negated))) must beFalse
    // with a Skolem constant in place of the function, P(q, q) would follow
    refutable(CNFConverter(List(ForAll(x, AtomicSentence(atom("P", x, Constant("Sk0")))), negated))) must beTrue
  }

  // 9-Inference-In-First-Order-Logic/ex_21
  "ch09_ex21: demodulation rewrites x + 0 to x wherever it occurs" in {
    def plus(s: Term, t: Term): Term  = Function("Plus", List(s, t))
    def times(s: Term, t: Term): Term = Function("Times", List(s, t))
    val zero = Constant("0")
    val rule = atom("Equal", plus(x, zero), x)
    def rewrite(p: Predicate): FOLResolution.FOLClause = FOLResolution.demodulate(rule, List(FOLLiteral(p)))
    rewrite(atom("Q", plus(A, zero))) must beEqualTo(List(FOLLiteral(atom("Q", A))))
    rewrite(atom("Q", times(plus(B, zero), A))) must beEqualTo(List(FOLLiteral(atom("Q", times(B, A)))))
    rewrite(atom("Q", plus(A, B))) must beEqualTo(List(FOLLiteral(atom("Q", plus(A, B)))))
  }

  // 9-Inference-In-First-Order-Logic/ex_26
  "ch09_ex26: two clauses resolve in two ways, to resolvents that are not variants of each other" in {
    val c1 = List(FOLLiteral(atom("P", x)), FOLLiteral(atom("Q", x)))
    val c2 = List(FOLLiteral(atom("P", A), positive = false), FOLLiteral(atom("Q", B), positive = false))
    val resolvents = FOLResolution.resolvents(c1, c2, "1").map(FOLResolution.canonical)
    val expected = List(
      List(FOLLiteral(atom("Q", A)), FOLLiteral(atom("Q", B), positive = false)),
      List(FOLLiteral(atom("P", B)), FOLLiteral(atom("P", A), positive = false))
    ).map(FOLResolution.canonical)
    expected.forall(resolvents.contains) must beTrue
    expected.distinct.size must beEqualTo(2)
  }

  // 9-Inference-In-First-Order-Logic/ex_29
  "ch09_ex29: resolution proves (A) from (B), but not (B) from (A), because of the Skolem functions" in {
    def geq(s: Term, t: Term): FOLSentence = AtomicSentence(atom("Geq", s, t))
    val sentenceA = ForAll(x, Exists(y, geq(x, y)))
    val sentenceB = Exists(y, ForAll(x, geq(x, y)))
    refutable(CNFConverter(List(sentenceB, !sentenceA))) must beTrue
    refutable(CNFConverter(List(sentenceA, !sentenceB))) must beFalse
  }
}

object Exercises09Spec {
  def atom(name: String, args: Term*): Predicate = Predicate(name, args.toList)

  val x: Variable = Variable("x")
  val y: Variable = Variable("y")
  val z: Variable = Variable("z")
  val A: Constant = Constant("A")
  val B: Constant = Constant("B")

  def g(s: Term, t: Term): Term = Function("G", List(s, t))
  def f(s: Term): Term          = Function("F", List(s))
  def father(s: Term): Term     = Function("Father", List(s))

  def number(n: Int): Term         = Constant(n.toString)
  def numbers(ns: Int*): List[Term] = ns.toList.map(number)
  def list(ns: Int*): Term          = Append.list(ns.map(number): _*)

  /** P(X, [X|Y]) and P(X, [Y|Z]) :- P(X, Z). */
  val member: List[DefiniteClause] = {
    val (vx, vy, vz) = (Variable("X"), Variable("Y"), Variable("Z"))
    List(
      DefiniteClause.fact(atom("P", vx, Append.cons(vx, vy))),
      DefiniteClause(List(atom("P", vx, vz)), atom("P", vx, Append.cons(vy, vz)))
    )
  }

  /** The crime knowledge base of section 9.3.1. */
  val crimeKB: List[DefiniteClause] = {
    val (west, nono, m1, america) = (Constant("West"), Constant("Nono"), Constant("M1"), Constant("America"))
    List(
      DefiniteClause(
        List(atom("American", x), atom("Weapon", y), atom("Sells", x, y, z), atom("Hostile", z)),
        atom("Criminal", x)
      ),
      DefiniteClause.fact(atom("Owns", nono, m1)),
      DefiniteClause.fact(atom("Missile", m1)),
      DefiniteClause(List(atom("Missile", x), atom("Owns", nono, x)), atom("Sells", west, x, nono)),
      DefiniteClause(List(atom("Missile", x)), atom("Weapon", x)),
      DefiniteClause(List(atom("Enemy", x, america)), atom("Hostile", x)),
      DefiniteClause.fact(atom("American", west)),
      DefiniteClause.fact(atom("Enemy", nono, america))
    )
  }

  /**
   * Depth-first, left-to-right backward chaining that tries the clauses in the order of the KB, as in exercise 9.9:
   * Left when a proof needs more than bound steps, otherwise the first answer, if any.
   */
  def boundedBC(
      kb: List[DefiniteClause],
      goals: List[Predicate],
      theta: Substitution,
      depth: Int,
      bound: Int
  ): Either[Int, Option[Substitution]] = goals match {
    case Nil                 => Right(Some(theta))
    case _ if depth > bound => Left(depth)
    case first :: rest =>
      val goal = Subst.atom(theta, first)
      kb.zipWithIndex.foldLeft[Either[Int, Option[Substitution]]](Right(None)) {
        case (Right(None), (clause, i)) =>
          val standardized = clause.standardize(s"$depth.$i")
          Unify.atoms(standardized.conclusion, goal, Some(theta)) match {
            case None    => Right(None)
            case Some(t) => boundedBC(kb, standardized.premises ++ rest, t, depth + 1, bound)
          }
        case (done, _) => done
      }
  }

  /**
   * Whether resolution derives the empty clause from the clauses: a fresh atom Goal is added to every clause, so that
   * the set of support of the query Goal starts from all of them.
   */
  def refutable(clauses: List[FOLClause]): Boolean = {
    val goal = Predicate("Goal", Nil)
    FOLResolution(clauses.map(_ :+ FOLLiteral(goal)), List(goal))
  }

  /** "Animals are X" and the negation of "the head of an X is the head of an animal". */
  def headOf(kind: String): List[FOLSentence] = {
    val (h, a, b) = (Variable("h"), Variable("a"), Variable("b"))
    def is(p: String, t: Term): FOLSentence = AtomicSentence(atom(p, t))
    def head(s: Term, t: Term): FOLSentence = AtomicSentence(atom("HeadOf", s, t))
    List(
      ForAll(a, is(kind, a) ==> is("Animal", a)),
      !ForAll(h, Exists(a, is(kind, a) & head(h, a)) ==> Exists(b, is("Animal", b) & head(h, b)))
    )
  }
}
