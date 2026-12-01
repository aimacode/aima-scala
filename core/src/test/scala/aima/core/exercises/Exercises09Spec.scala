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
    // as in the community answer
    Unify(atom("Older", father(y), y), atom("Older", father(x), Constant("John")))
      .map(t => List(x, y).map(Subst.term(t, _))) must beSome(List[Term](Constant("John"), Constant("John")))
  }

  // 9-Inference-In-First-Order-Logic/ex_5
  "ch09_ex5: the most general unifiers of the four pairs, with the occurs check failing on the last" in {
    unifies(atom("P", A, A, B), atom("P", x, y, z)) must beSome(true)
    unifies(atom("Q", y, g(A, B)), atom("Q", g(x, x), y)) must beNone
    unifies(atom("Older", father(y), y), atom("Older", father(x), Constant("Jerry"))) must beSome(true)
    unifies(atom("Knows", father(y), y), atom("Knows", x, x)) must beNone
    Unify(atom("Older", father(y), y), atom("Older", father(x), Constant("Jerry")))
      .map(t => List(x, y).map(Subst.term(t, _))) must beSome(List[Term](Constant("Jerry"), Constant("Jerry")))
    // as in the community answer: the most general unifiers
    Unify(atom("P", A, A, B), atom("P", x, y, z)).map(t => List(x, y, z).map(Subst.term(t, _))) must
      beSome(List[Term](A, A, B))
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
    // as in the community answer: the solutions in order, and none for the empty list
    FOLBCAsk(member, atom("P", a, list())).toList must beEmpty
    FOLBCAsk(member, atom("P", number(2), Append.list(number(1), a, number(3)))).map(Subst.term(_, a)).toList must
      beEqualTo(numbers(2))
  }

  // 9-Inference-In-First-Order-Logic/ex_19
  "ch09_ex19: the member predicate answers A = 1, 2, 3 for P(A, [1,2,3]) and A = 2 for P(2, [1,A,3])" in {
    val a = Variable("A")
    FOLBCAsk(member, atom("P", a, list(1, 2, 3))).map(Subst.term(_, a)).toList must beEqualTo(numbers(1, 2, 3))
    // as in the community answer: the solutions in order, and none for the empty list
    FOLBCAsk(member, atom("P", a, list())).toList must beEmpty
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

  // 9-Inference-In-First-Order-Logic/ex_10
  "ch09_ex10: one definite clause and 9 ground facts encode any 3-SAT problem" in {
    // as in the community answer: one definite clause and 9 ground facts encode any 3-SAT problem
    val (t, fl) = (Constant("T"), Constant("F"))
    val facts = DefiniteClause.fact(atom("Not", t, fl)) :: DefiniteClause.fact(atom("Not", fl, t)) ::
      (for { a <- List(t, fl); b <- List(t, fl); c <- List(t, fl) if List(a, b, c) != List(fl, fl, fl) } yield
        DefiniteClause.fact(atom("Or", a, b, c)))
    facts.size must beEqualTo(9)
    // the single definite clause of the community answer for a 3-SAT problem over X1, X2, X3
    def satClause(clauses: List[List[Int]]): DefiniteClause = {
      def literal(l: Int): Term = Variable(if (l > 0) s"x$l" else s"n${-l}")
      DefiniteClause(
        (1 to 3).toList.map(i => atom("Not", Variable(s"x$i"), Variable(s"n$i"))) ++
          clauses.map(c => atom("Or", c.map(literal): _*)),
        atom("Satisfiable")
      )
    }
    val satisfiable = List(List(1, 2, -3), List(-1, 2, 3), List(-2, -3, 1), List(-1, -2, -3))
    FOLBCAsk(facts :+ satClause(satisfiable), atom("Satisfiable")).headOption must beSome
    val allSigns = for { a <- List(1, -1); b <- List(1, -1); c <- List(1, -1) } yield List(a, 2 * b, 3 * c)
    FOLBCAsk(facts :+ satClause(allSigns), atom("Satisfiable")).headOption must beNone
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
    // as in the community answer
    val c3 = List(FOLLiteral(atom("P", A), positive = false), FOLLiteral(atom("P", B), positive = false))
    FOLResolution.resolvents(c1, c3, "1").map(FOLResolution.canonical).toSet must beEqualTo(
      List(
        List(FOLLiteral(atom("Q", A)), FOLLiteral(atom("P", B), positive = false)),
        List(FOLLiteral(atom("Q", B)), FOLLiteral(atom("P", A), positive = false))
      ).map(FOLResolution.canonical).toSet
    )
  }

  // 9-Inference-In-First-Order-Logic/ex_29
  "ch09_ex29: resolution proves (A) from (B), but not (B) from (A), because of the Skolem functions" in {
    def geq(s: Term, t: Term): FOLSentence = AtomicSentence(atom("Geq", s, t))
    val sentenceA = ForAll(x, Exists(y, geq(x, y)))
    val sentenceB = Exists(y, ForAll(x, geq(x, y)))
    refutable(CNFConverter(List(sentenceB, !sentenceA))) must beTrue
    refutable(CNFConverter(List(sentenceA, !sentenceB))) must beFalse
  }

  import Exercises09Parity._

  // 9-Inference-In-First-Order-Logic/ex_11
  "ch09_ex11: depth-bounded backward chaining proves 7 <= 3 + 9 from the eight axioms" in {
    iterativeDeepening(leqKB(3, 7), atom("Leq", n(7), plus(n(3), n(9))), 5) must beSome
  }

  // 9-Inference-In-First-Order-Logic/ex_12
  "ch09_ex12: depth-bounded backward chaining proves 5 <= 4 + 9 from the eight axioms" in {
    iterativeDeepening(leqKB(4, 5), atom("Leq", n(5), plus(n(4), n(9))), 5) must beSome
  }

  // 9-Inference-In-First-Order-Logic/ex_13
  "ch09_ex13: with no brothers or sisters, the father of the man is the speaker, by resolution with equality" in {
    val List(hisFather, man, myFather, me) = List("HisFather", "Man", "MyFather", "Me").map(Constant(_))
    val (p, q) = (Variable("p"), Variable("q"))
    val clauses = List(
      List(FOLLiteral(atom("Father", hisFather, man))),
      List(FOLLiteral(atom("Father", myFather, me))),
      List(FOLLiteral(atom("Son", hisFather, myFather))),
      List(FOLLiteral(atom("Son", x, y), positive = false), FOLLiteral(atom("Child", x, y))),
      List(FOLLiteral(atom("Father", p, me), positive = false), FOLLiteral(atom("Child", q, p), positive = false),
        FOLLiteral(atom("Equal", q, me)))
    )
    FOLResolution(clauses, List(atom("Father", me, man)), equality = true, maxClauses = 5000) must beTrue
  }

  // 9-Inference-In-First-Order-Logic/ex_16
  "ch09_ex16: bounded backward chaining enumerates horses, each entailed, and the bound cuts an infinite branch" in {
    val h                = Variable("h")
    val (answers, cut)   = allAnswers(horseKB, atom("Horse", h), 4)
    val horses           = answers.map(Subst.term(_, h)).distinct
    horses must containAllOf(List[Term](Constant("Bluebeard"), Constant("Charlie")))
    horses.forall(t => FOLFCAsk(horseKB, atom("Horse", t)).isDefined) must beTrue
    cut must beTrue
  }

  // 9-Inference-In-First-Order-Logic/ex_20
  "ch09_ex20: sorting by definite clauses gives the sorted list" in {
    val leq = for { i <- (1 to 5).toList; j <- (i to 5).toList } yield DefiniteClause.fact(atom("Leq", n(i), n(j)))
    val s   = Variable("s")
    List(List(3, 1, 2), List(5, 4, 3, 2), List(1, 2, 3), List(2, 5, 1, 4), List(4)).forall { l =>
      FOLBCAsk(sortKB ++ leq, atom("Sort", list(l: _*), s)).headOption.map(t => toInts(Subst.term(t, s))) ==
        Some(l.sorted)
    } must beTrue
  }

  // 9-Inference-In-First-Order-Logic/ex_22
  "ch09_ex22: Solve returns a path of successors from A that ends in a goal" in {
    val p    = Variable("p")
    val path = FOLBCAsk(searchKB, atom("Solve", Constant("A"), p)).headOption.map(t => toNames(Subst.term(t, p)))
    path.flatMap(_.headOption) must beSome("A")
    path.flatMap(_.lastOption).exists(last => searchKB.contains(DefiniteClause.fact(atom("Goal", Constant(last))))) must beTrue
    path.exists(ps => ps.zip(ps.drop(1)).forall {
      case (a, b) => searchKB.contains(DefiniteClause.fact(atom("Successor", Constant(a), Constant(b))))
    }) must beTrue
  }

  // 9-Inference-In-First-Order-Logic/ex_23
  "ch09_ex23: forward chaining with an iteration bound answers Ancestor(Mother(y), John) with y = John" in {
    val (john, v) = (Constant("John"), Variable("y"))
    def mother(t: Term): Term = Function("Mother", List(t))
    boundedFC(atom("Ancestor", mother(v), john), 5).map(Subst.term(_, v)) must beSome(john: Term)
    boundedFC(atom("Ancestor", mother(mother(v)), john), 5).map(Subst.term(_, v)) must beSome(john: Term)
    boundedFC(atom("Ancestor", mother(john), mother(mother(john))), 5) must beNone
  }

  // 9-Inference-In-First-Order-Logic/ex_6
  "ch09_ex6: the subsumption lattice of Employs(Mother(John), Father(Richard)) has 9 nodes and one top" in {
    var fresh = 0
    def generalizations(t: Term): List[Term] = {
      fresh += 1
      val variable: Term = Variable(s"v$fresh")
      t match {
        case Function(name, args) =>
          variable :: args.foldRight(List(List.empty[Term]))((a, acc) => for { g <- generalizations(a); rest <- acc } yield g :: rest)
            .map(Function(name, _))
        case other => List(variable, other)
      }
    }
    val base = atom("Employs", Function("Mother", List(Constant("John"))), Function("Father", List(Constant("Richard"))))
    val lattice = base.args.foldRight(List(List.empty[Term]))((a, acc) => for { g <- generalizations(a); rest <- acc } yield g :: rest)
      .map(Predicate("Employs", _))
    def subsumes(p: Predicate, q: Predicate): Boolean = Subsumption.subsumes(List(FOLLiteral(p)), List(FOLLiteral(q)))
    lattice.size must beEqualTo(9)
    lattice.forall(node => Unify(node, base).isDefined && subsumes(node, base)) must beTrue
    (for { p <- lattice; c <- lattice if p != c && subsumes(p, c) && !subsumes(c, p) } yield Unify(p, c).isDefined)
      .forall(b => b) must beTrue
    val top = lattice.filter(node => lattice.forall(subsumes(node, _)))
    top.size must beEqualTo(1)
    top.head.args.forall(_.isInstanceOf[Variable]) must beTrue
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

/** The definite-clause knowledge bases and the bounded inference of the exercises of chapter 9. */
object Exercises09Parity {
  import Exercises09Spec.{atom, x, y, z}

  def n(i: Int): Term             = Constant(i.toString)
  def plus(s: Term, t: Term): Term = Function("Plus", List(s, t))

  /** The eight axioms of the exercises on <=, with the facts 0 <= a and b <= 9. */
  def leqKB(a: Int, b: Int): List[DefiniteClause] = {
    val w = Variable("w")
    List(
      DefiniteClause.fact(atom("Leq", n(0), n(a))),
      DefiniteClause.fact(atom("Leq", n(b), n(9))),
      DefiniteClause.fact(atom("Leq", x, x)),
      DefiniteClause.fact(atom("Leq", x, plus(x, n(0)))),
      DefiniteClause.fact(atom("Leq", plus(x, n(0)), x)),
      DefiniteClause.fact(atom("Leq", plus(x, y), plus(y, x))),
      DefiniteClause(List(atom("Leq", w, y), atom("Leq", x, z)), atom("Leq", plus(w, x), plus(y, z))),
      DefiniteClause(List(atom("Leq", x, y), atom("Leq", y, z)), atom("Leq", x, z))
    )
  }

  /** Depth-first backward chaining in which a rule may be used only at nesting depth below the bound: the answers
    * and whether the bound cut some branch.
    */
  def allAnswers(kb: List[DefiniteClause], query: Predicate, bound: Int): (List[Substitution], Boolean) = {
    var counter = 0
    var cut     = false
    def prove(goals: List[(Predicate, Int)], theta: Substitution): List[Substitution] = goals match {
      case Nil => List(theta)
      case (g, depth) :: rest =>
        val goal = Subst.atom(theta, g)
        kb.flatMap { clause =>
          if (clause.premises.nonEmpty && depth >= bound) {
            if (Unify(clause.conclusion, goal).isDefined) cut = true
            Nil
          } else {
            counter += 1
            val standardized = clause.standardize(counter.toString)
            Unify.atoms(standardized.conclusion, goal, Some(theta)).toList.flatMap { t =>
              prove(standardized.premises.map(p => (p, depth + 1)) ++ rest, t)
            }
          }
        }
    }
    val answers = prove(List((query, 0)), Map.empty)
    (answers, cut)
  }

  /** Iterative deepening of the bound of backward chaining: the first answer within maxDepth. */
  def iterativeDeepening(kb: List[DefiniteClause], query: Predicate, maxDepth: Int): Option[Substitution] =
    (1 to maxDepth).iterator.map(d => firstAnswer(kb, query, d)).collectFirst { case Some(t) => t }

  /** The first answer of depth-first backward chaining with the bound on the nesting depth of the rules. */
  def firstAnswer(kb: List[DefiniteClause], query: Predicate, bound: Int): Option[Substitution] = {
    var counter = 0
    def prove(goals: List[(Predicate, Int)], theta: Substitution): Option[Substitution] = goals match {
      case Nil => Some(theta)
      case (g, depth) :: rest =>
        val goal = Subst.atom(theta, g)
        kb.iterator.filter(c => c.premises.isEmpty || depth < bound).map { clause =>
          counter += 1
          val standardized = clause.standardize(counter.toString)
          Unify.atoms(standardized.conclusion, goal, Some(theta))
            .flatMap(t => prove(standardized.premises.map(p => (p, depth + 1)) ++ rest, t))
        }.collectFirst { case Some(t) => t }
    }
    prove(List((query, 0)), Map.empty)
  }

  /** The horse sentences as definite clauses; G is the Skolem function of the parent of a mammal. */
  val horseKB: List[DefiniteClause] = List(
    DefiniteClause(List(atom("Horse", x)), atom("Mammal", x)),
    DefiniteClause(List(atom("Cow", x)), atom("Mammal", x)),
    DefiniteClause(List(atom("Pig", x)), atom("Mammal", x)),
    DefiniteClause(List(atom("Offspring", x, y), atom("Horse", y)), atom("Horse", x)),
    DefiniteClause.fact(atom("Horse", Constant("Bluebeard"))),
    DefiniteClause.fact(atom("Parent", Constant("Bluebeard"), Constant("Charlie"))),
    DefiniteClause(List(atom("Offspring", x, y)), atom("Parent", y, x)),
    DefiniteClause(List(atom("Parent", x, y)), atom("Offspring", y, x)),
    DefiniteClause(List(atom("Mammal", x)), atom("Parent", Function("G", List(x)), x))
  )

  /** Sorting by permutation, as definite clauses. */
  val sortKB: List[DefiniteClause] = {
    val List(h, t, r, l, s) = List("h", "t", "r", "l", "s").map(Variable(_))
    def cons(a: Term, b: Term): Term = Append.cons(a, b)
    val nil = Append.EmptyList
    List(
      DefiniteClause.fact(atom("Select", x, cons(x, t), t)),
      DefiniteClause(List(atom("Select", x, t, r)), atom("Select", x, cons(h, t), cons(h, r))),
      DefiniteClause.fact(atom("Perm", nil, nil)),
      DefiniteClause(List(atom("Select", h, l, r), atom("Perm", r, t)), atom("Perm", l, cons(h, t))),
      DefiniteClause.fact(atom("Sorted", nil)),
      DefiniteClause.fact(atom("Sorted", cons(x, nil))),
      DefiniteClause(List(atom("Leq", x, y), atom("Sorted", cons(y, t))), atom("Sorted", cons(x, cons(y, t)))),
      DefiniteClause(List(atom("Perm", l, s), atom("Sorted", s)), atom("Sort", l, s))
    )
  }

  /** A small state graph and the Solve predicate. */
  val searchKB: List[DefiniteClause] = {
    val p = Variable("p")
    List(("A", "B"), ("A", "C"), ("B", "D"), ("C", "E"), ("D", "F")).map {
      case (a, b) => DefiniteClause.fact(atom("Successor", Constant(a), Constant(b)))
    } ++ List(
      DefiniteClause.fact(atom("Goal", Constant("E"))),
      DefiniteClause(List(atom("Goal", x)), atom("Solve", x, Append.cons(x, Append.EmptyList))),
      DefiniteClause(List(atom("Successor", x, y), atom("Solve", y, p)), atom("Solve", x, Append.cons(x, p)))
    )
  }

  def toTerms(t: Term): List[Term] = t match {
    case Function("Cons", List(h, rest)) => h :: toTerms(rest)
    case _                               => Nil
  }
  def toInts(t: Term): List[Int]     = toTerms(t).map(_.toString.toInt)
  def toNames(t: Term): List[String] = toTerms(t).map(_.toString)

  /** Forward chaining from Ancestor(Mother(x), x) with Ancestor(x, y) & Ancestor(y, z) => Ancestor(x, z), for at
    * most the given number of rounds: the answer of the query, if it is found within them.
    */
  def boundedFC(query: Predicate, rounds: Int): Option[Substitution] = {
    var counter = 0
    def fresh(p: Predicate): Predicate = {
      counter += 1
      Subst.atom(p.variables.map(v => v -> (Variable(s"${v.name}#$counter"): Term)).toMap, p)
    }
    def answer(facts: List[Predicate]): Option[Substitution] = facts.iterator.map(f => Unify(query, fresh(f))).collectFirst {
      case Some(t) => t
    }
    @scala.annotation.tailrec
    def loop(facts: List[Predicate], round: Int): Option[Substitution] = answer(facts) match {
      case found @ Some(_) => found
      case None if round >= rounds => None
      case None =>
        val derived = for {
          f1 <- facts.map(fresh)
          f2 <- facts.map(fresh)
          t1 <- Unify.atoms(atom("Ancestor", x, y), f1, Some(Map.empty)).toList
          t2 <- Unify.atoms(atom("Ancestor", y, z), f2, Some(t1)).toList
        } yield Subst.atom(t2, atom("Ancestor", x, z))
        loop((facts ++ derived).distinctBy(p => FOLResolution.canonical(List(FOLLiteral(p)))), round + 1)
    }
    loop(List(atom("Ancestor", Function("Mother", List(x)), x)), 0)
  }
}
