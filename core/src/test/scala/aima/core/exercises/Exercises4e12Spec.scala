package aima.core.exercises

import aima.core.probability._
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * Tests of the exercises new in the 4th edition, chapter 12 (Quantifying Uncertainty), of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises4e12Spec extends Specification {
  import Exercises4e12Spec._

  // 4e/12/UXYI
  "ch4e12_ex4: one value of the missing entries makes X and Y independent" in {
    val (x, y) = (RandomVariable.boolean("X"), RandomVariable.boolean("Y"))
    val found = (0 to 20).toList.map { k =>
      val a = k / 100.0
      JointDistribution(List(x, y), Map(List(true, true) -> 0.6, List(true, false) -> 0.2, List(false, true) -> a,
        List(false, false) -> (0.2 - a))) // the table sums to 1
    }.filter(_.isIndependent(List(x, y)))
    found.size must_== 1
    found.head.table.values.sum must beCloseTo(1.0, 1e-12)
    found.head.ask(x, Map(y -> true))(true) must beCloseTo(found.head.ask(x, Map.empty[RandomVariable[Boolean], Boolean])(true), 1e-12)
  }

  // 4e/12/UXYS
  "ch4e12_ex5: the marginals of X and Y recovered from four entries of their joint" in {
    val (x, y) = (RandomVariable[Int]("X", List(1, 2, 3)), RandomVariable[Int]("Y", List(1, 2, 3)))
    val given  = Map((1, 1) -> 1.0 / 4, (1, 2) -> 1.0 / 16, (2, 1) -> 1.0 / 6, (2, 2) -> 1.0 / 24)
    val x3     = 1.0 / 6
    val ratio  = given((1, 1)) / given((2, 1)) // P(X = 1) / P(X = 2)
    val x2     = (1 - x3) / (ratio + 1)
    val px     = Map(1 -> ratio * x2, 2 -> x2, 3 -> x3)
    val py0    = Map(1 -> given((1, 1)) / px(1), 2 -> given((1, 2)) / px(1))
    val py     = py0.updated(3, 1 - py0(1) - py0(2))
    // as in the authors' answer
    List(1, 2, 3).map(px) must beCloseToList(List(1.0 / 2, 1.0 / 3, 1.0 / 6))
    List(1, 2, 3).map(py) must beCloseToList(List(1.0 / 2, 1.0 / 8, 3.0 / 8))
    val joint = JointDistribution[Int](List(x, y), (for {
      i <- List(1, 2, 3)
      j <- List(1, 2, 3)
    } yield (List(i, j), px(i) * py(j))).toMap)
    given.forall { case ((i, j), v) => math.abs(joint.table(List(i, j)) - v) < 1e-12 } must beTrue
    joint.isIndependent(List(x, y)) must beTrue
    List((1, 3), (2, 3), (3, 1), (3, 2), (3, 3)).map { case (i, j) => joint.table(List(i, j)) } must
      beCloseToList(List(3.0 / 16, 1.0 / 8, 1.0 / 12, 1.0 / 48, 1.0 / 16))
  }

  // 4e/12/UAIB
  "ch4e12_ex6: the entries that make A and B independent, and B and C independent given A" in {
    val (a, b, c) = (bit("A"), bit("B"), bit("C"))
    val grid      = (0 to 100).toList.map(_ / 100.0)
    // (a) A and B independent, the table summing to 1
    val found = grid.flatMap { x =>
      val y = 0.6 - x
      val p = JointDistribution(List(a, b), Map(List(0, 0) -> 0.1, List(0, 1) -> 0.3, List(1, 0) -> x, List(1, 1) -> y))
      if (y >= -1e-12 && p.isIndependent(List(a, b))) List(p) else Nil
    }
    found.size must_== 1
    found.head.table.values.sum must beCloseTo(1.0, 1e-12)
    // (b) B and C independent given A, the table summing to 1: x fixes the slice A = 0, and then y (with z = what is
    // left) the slice A = 1
    val known = Map(List(0, 0, 0) -> 0.01, List(0, 0, 1) -> 0.02, List(0, 1, 0) -> 0.03, List(1, 0, 0) -> 0.01,
      List(1, 0, 1) -> 0.1)
    def independentSlice(cells: List[Double]): Boolean =
      cells.forall(_ > 0) && JointDistribution[Int](List(b, c), List(List(0, 0), List(0, 1), List(1, 0), List(1, 1)).zip(cells).toMap)
        .isIndependent(List(b, c))
    val xs = grid.filter(x => independentSlice(List(known(List(0, 0, 0)), known(List(0, 0, 1)), known(List(0, 1, 0)), x)))
    xs.size must_== 1
    val left = 1 - known.values.sum - xs.head
    val ys   = grid.filter(y => independentSlice(List(known(List(1, 0, 0)), known(List(1, 0, 1)), y, left - y)))
    ys.size must_== 1
    val p = JointDistribution(List(a, b, c), known ++ Map(List(0, 1, 1) -> xs.head, List(1, 1, 0) -> ys.head,
      List(1, 1, 1) -> (left - ys.head)))
    p.table.values.sum must beCloseTo(1.0, 1e-12)
    independentGiven(p, b, c, List(a)) must beTrue
  }

  // 4e/12/UTAB
  "ch4e12_ex7: the chain rule and the independences of the chain A -> B -> C -> D" in {
    val chain = boolNet(
      List(("A", Nil, cpt0(0.8)), ("B", List("A"), cpt1(0.9, 0.6)), ("C", List("B"), cpt1(0.8, 0.8)),
        ("D", List("C"), cpt1(0.25, 0.5)))
    )
    val p = jointOf(chain)
    // (a), (b) the chain rule and the sum over A, by enumeration, match the joint
    isClose(prob(p, ev("A" -> true, "B" -> false)),
      EnumerationAsk(v("A"), ev(), chain)(true) * EnumerationAsk(v("B"), ev("A" -> true), chain)(false)) must beTrue
    isClose(prob(p, ev("B" -> true)), EnumerationAsk(v("B"), ev(), chain)(true)) must beTrue
    // (d) with the independences of the chain, the joint is the product of the CPTs
    val world = ev("A" -> true, "B" -> false, "C" -> true, "D" -> true)
    isClose(prob(p, world), chain.nodes.map(n => n.p(world(n.variable), world)).product) must beTrue
    List(ev(), ev("D" -> true), ev("A" -> true, "D" -> false)).forall { e =>
      List(true, false).forall(x => isClose(EnumerationAsk(v("C"), e, chain)(x), EliminationAsk(v("C"), e, chain)(x)))
    } must beTrue
  }

  // 4e/12/UTFA
  "ch4e12_ex8: the identities that hold for every joint distribution of A, B, C" in {
    val random = new Random(8L)
    val p      = randomJoint(List("A", "B", "C"), random)
    def marginal(names: String*): Event[Boolean] => Double = e => prob(p, restrict(e, names))
    def c(names: String, given: String): Event[Boolean] => Double =
      e => cond(p, restrict(e, letters(names)), restrict(e, letters(given)))
    def times(fs: (Event[Boolean] => Double)*): Event[Boolean] => Double = e => fs.map(_(e)).product
    val abc = marginal("A", "B", "C")
    val identities = List(
      "i"    -> ((marginal("A", "B"), times(marginal("A"), marginal("B")))),
      "ii"   -> ((c("A", "B"), times(marginal("A"), marginal("B")))),
      "iii"  -> ((marginal("A", "B"), (e: Event[Boolean]) => marginal("A")(e) * marginal("B")(e) - c("A", "B")(e))),
      "iv"   -> ((abc, times(c("A", "BC"), c("B", "C"), marginal("C")))),
      "v"    -> ((abc, times(c("C", "AB"), marginal("A"), marginal("B")))),
      "vi"   -> ((abc, times(c("A", "B"), c("B", "C"), marginal("C")))),
      "vii"  -> ((abc, times(c("A", "BC"), c("B", "AC"), c("C", "AB")))),
      "viii" -> ((abc, times(c("CB", "A"), marginal("A")))),
      "ix"   -> ((abc, times(c("C", "AB"), marginal("A", "B")))),
      "x" -> ((
        marginal("A", "B"),
        (e: Event[Boolean]) =>
          List(true, false).map { value =>
            cond(p, ev("A" -> e(v("A"))), ev("B" -> e(v("B")), "C" -> value)) * cond(p, ev("B" -> e(v("B"))), ev("C" -> value)) *
              prob(p, ev("C" -> value))
          }.sum
      ))
    )
    // as in the authors' answer
    identities.collect { case (k, (l, r)) if holds(p, l, r) => k }.sorted must_== List("iv", "ix", "viii", "x")
    // (vii): the product is P(A,B,C)^3 / (P(A,B) P(A,C) P(B,C)); the authors' answer writes 3 P(A,B,C) in the
    // numerator
    holds(p, identities(6)._2._2, e => math.pow(abc(e), 3.0) / (marginal("A", "B")(e) * marginal("A", "C")(e) * marginal("B", "C")(e))) must beTrue
    // (xi) true, as in the authors' answer; (xii) and (xiii) are true as well (the authors' answer says false): Y
    // independent of (X, Z), or all three independent, gives X independent of Y given Z
    List(List(List("X", "Z"), List("Y", "Z")), List(List("X", "Z"), List("Y")), List(List("X"), List("Y"), List("Z"))).forall {
      scopes => independentGiven(randomJoint(List("X", "Y", "Z"), random, scopes), v("X"), v("Y"), List(v("Z")))
    } must beTrue
    independentGiven(randomJoint(List("X", "Y", "Z"), random), v("X"), v("Y"), List(v("Z"))) must beFalse
  }

  // 4e/12/UABC
  "ch4e12_ex9: the independences that a factorization of the joint implies, and those it does not" in {
    val random = new Random(9L)
    // the distributions of (a), (b) and (e) built from factors satisfy their assumptions, which isIndependent
    // recognizes, and a generic joint does not
    val a = randomJoint(List("A", "B", "C"), random, List(List("A"), List("B", "C")))
    independentGiven(a, v("A"), v("B"), List(v("C"))) must beTrue
    val ac = JointDistribution[Boolean](List(v("A"), v("C")), events(List(v("A"), v("C"))).map(e => (List(e(v("A")), e(v("C"))), prob(a, e))).toMap)
    ac.isIndependent(List(v("A"), v("C"))) must beTrue
    val b = randomJoint(List("A", "B", "C"), random, List(List("A", "C"), List("B", "C")))
    independentGiven(b, v("A"), v("B"), List(v("C"))) must beTrue
    val generic = randomJoint(List("A", "B", "C"), random)
    independentGiven(generic, v("A"), v("B"), List(v("C"))) must beFalse
    independentGiven(generic, v("A"), v("B"), Nil) must beFalse
    // every conditional distribution of the generic joint sums to 1 over its own variable
    events(List(v("B"), v("C"))).forall { given =>
      isClose(List(true, false).map(x => cond(generic, ev("A" -> x), given)).sum, 1.0)
    } must beTrue
  }

  // 4e/12/UEQV
  "ch4e12_ex10: P(B | A, C) from P(A), P(B | A), P(C | A, B), and P(C) when A and B are independent" in {
    val random = new Random(10L)
    val p      = randomJoint(List("A", "B", "C"), random)
    def pr(event: Event[Boolean], given: Event[Boolean] = ev()): Double = cond(p, event, given)
    def at(e: Event[Boolean], name: String): Boolean = e(v(name))
    // (b) P(B | A, C) from P(A), P(B | A), P(C | A, B), as in the authors' answer
    def bayes(e: Event[Boolean]): Double = {
      def term(b: Boolean): Double =
        pr(ev("A" -> at(e, "A"))) * pr(ev("B" -> b), ev("A" -> at(e, "A"))) * pr(ev("C" -> at(e, "C")), ev("A" -> at(e, "A"), "B" -> b))
      term(at(e, "B")) / List(true, false).map(term).sum
    }
    holds(p, e => pr(ev("B" -> at(e, "B")), ev("A" -> at(e, "A"), "C" -> at(e, "C"))), bayes) must beTrue
    // (c) with A and B independent, P(C) = sum_a P(a | B) P(C | a), as in the authors' answer
    val q = jointOf(randomNet(List(("A", Nil), ("B", Nil), ("C", List("A", "B"))), random))
    holds(q, e => prob(q, ev("C" -> at(e, "C"))), e => List(true, false).map { a =>
      cond(q, ev("A" -> a), ev("B" -> at(e, "B"))) * cond(q, ev("C" -> at(e, "C")), ev("A" -> a))
    }.sum) must beTrue
  }

  // 4e/12/USRV
  "ch4e12_ex11: the independences of a chain, a fork and a collider" in {
    val random = new Random(11L)
    // distributions with the independences of a chain, a fork and a collider: isIndependent tells which of them
    // hold, and none holds on a generic joint
    val chain    = randomJoint(List("A", "B", "C"), random, List(List("A", "B"), List("B", "C")))
    val collider = jointOf(randomNet(List(("A", Nil), ("C", Nil), ("B", List("A", "C"))), random))
    val generic  = randomJoint(List("A", "B", "C"), random)
    independentGiven(chain, v("A"), v("C"), List(v("B"))) must beTrue
    independentGiven(chain, v("A"), v("C"), Nil) must beFalse
    independentGiven(collider, v("A"), v("C"), Nil) must beTrue
    independentGiven(collider, v("A"), v("C"), List(v("B"))) must beFalse
    independentGiven(generic, v("A"), v("C"), List(v("B"))) must beFalse
    independentGiven(generic, v("A"), v("C"), Nil) must beFalse
  }

  // 4e/12/USPT
  "ch4e12_ex12: P(b | D), P(A) and P(A | D) as sums over the other variables" in {
    val random = new Random(12L)
    val p      = randomJoint(List("A", "B", "C", "D"), random)
    def pr(event: Event[Boolean], given: Event[Boolean] = ev()): Double = cond(p, event, given)
    def at(e: Event[Boolean], name: String): Boolean = e(v(name))
    val tf = List(true, false)
    // (i) P(b | D), (ii) P(A), (iii) P(A | D), as in the authors' answer
    holds(p, e => tf.map(a => pr(ev("A" -> a), ev("D" -> at(e, "D"))) * pr(ev("B" -> at(e, "B")), ev("A" -> a, "D" -> at(e, "D")))).sum,
      e => pr(ev("B" -> at(e, "B")), ev("D" -> at(e, "D")))) must beTrue
    holds(p, e => (for {
      b <- tf
      c <- tf
      d <- tf
    } yield pr(ev("A" -> at(e, "A"))) * pr(ev("B" -> b), ev("A" -> at(e, "A"))) *
      pr(ev("C" -> c), ev("A" -> at(e, "A"), "B" -> b)) * pr(ev("D" -> d), ev("A" -> at(e, "A"), "B" -> b, "C" -> c))).sum,
      e => pr(ev("A" -> at(e, "A")))) must beTrue
    def ratio(e: Event[Boolean]): Double = {
      def num(a: Boolean): Double =
        tf.map(b => pr(ev("A" -> a), ev("B" -> b, "D" -> at(e, "D"))) * pr(ev("B" -> b), ev("D" -> at(e, "D"))) *
          pr(ev("D" -> at(e, "D")))).sum
      num(at(e, "A")) / tf.map(num).sum
    }
    holds(p, ratio, e => pr(ev("A" -> at(e, "A")), ev("D" -> at(e, "D")))) must beTrue
  }

  // 4e/12/UFPM
  "ch4e12_ex13: the posterior of a friendly visitor at night, and the P(fuzzy | basement) that gives P(fuzzy) = 0.8" in {
    // (a) Friendly -> Night
    val friendly  = boolNet(List(("Friendly", Nil, cpt0(0.75)), ("Night", List("Friendly"), cpt1(1 - 0.9, 1.0))))
    val posterior = EnumerationAsk(v("Friendly"), ev("Night" -> true), friendly)
    isClose(posterior(true), EliminationAsk(v("Friendly"), ev("Night" -> true), friendly)(true)) must beTrue
    isClose(posterior(true) + posterior(false), 1.0) must beTrue
    // (b) Attic -> Fuzzy: the P(fuzzy | basement) that gives P(fuzzy) = 0.8, by search
    val found = (0 to 100).toList
      .map(k => boolNet(List(("Attic", Nil, cpt0(0.5)), ("Fuzzy", List("Attic"), cpt1(1.0, k / 100.0)))))
      .filter(n => isClose(EnumerationAsk(v("Fuzzy"), ev(), n)(true), 0.8))
    found.size must_== 1
    isClose(EnumerationAsk(v("Fuzzy"), ev("Attic" -> true), found.head)(true), 1.0) must beTrue
  }

  // 4e/12/UBRV2
  "ch4e12_ex14: the P(b | -a) that gives P(b) = 0.75 when P(b | a) = 1" in {
    val x = (0.75 - 1 * 0.5) / 0.5
    x must_== 0.5 // as in the authors' answer
    val bn = boolNet(List(("A", Nil, cpt0(0.5)), ("B", List("A"), cpt1(1.0, x))))
    isClose(EnumerationAsk(v("B"), ev(), bn)(true), 0.75) must beTrue
  }

  // 4e/12/UHHT
  "ch4e12_ex15: the posterior of the third coin after heads, heads, tails" in {
    val heads = Map("1" -> 0.5, "2" -> 0.25, "3" -> 0.75)
    val coin  = RandomVariable[String]("Coin", List("1", "2", "3"))
    val flips = (1 to 3).toList.map(i => RandomVariable[String](s"Flip$i", List("H", "T")))
    val bn = BayesNet[String](
      BayesNode[String](coin, Nil, Map(List.empty[String] -> coin.domain.map(c => (c, 1.0 / 3)).toMap)) ::
        flips.map(f => BayesNode[String](f, List(coin), heads.map { case (c, h) => (List(c), Map("H" -> h, "T" -> (1 - h))) }))
    )
    val evidence = flips.zip(List("H", "H", "T")).toMap
    EnumerationAsk(coin, evidence, bn)("3") must beCloseTo(9.0 / 20, 1e-12) // as in the authors' answer
    EliminationAsk(coin, evidence, bn)("3") must beCloseTo(9.0 / 20, 1e-12)
  }

  // 4e/12/FISH
  "ch4e12_ex17: the probability of a good fishing day from the rain, the catch and the wind" in {
    val (f, w, c, r) = (yes("F"), yes("W"), RandomVariable[String]("C", List("none", "some", "lots")), yes("R"))
    def cpt(p: Double): Distribution[String] = Map("T" -> p, "F" -> (1 - p))
    val bn = BayesNet[String](
      List(
        BayesNode[String](f, Nil, Map(List.empty[String] -> cpt(0.1))),
        BayesNode[String](w, List(f), Map(List("T") -> cpt(0.2), List("F") -> cpt(0.5))),
        BayesNode[String](c, List(f), Map(List("T") -> Map("none" -> 0.3, "some" -> 0.4, "lots" -> 0.3),
          List("F") -> Map("none" -> 0.7, "some" -> 0.2, "lots" -> 0.1))),
        BayesNode[String](r, List(f), Map(List("T") -> cpt(0.1), List("F") -> cpt(0.4)))
      )
    )
    def goodDay(rain: String, fish: String, wind: String): Double = EnumerationAsk(f, Map(r -> rain, c -> fish, w -> wind), bn)("T")
    // (i) and (ii) as in the authors' answer, which rounds them to .005 and .4
    round4(goodDay("T", "none", "T")) must_== 0.0047
    round4(goodDay("F", "lots", "F")) must_== 0.4444
    // (iii) the authors' answer gives .04, taking P(R = true | F = false) = .9 for .4
    round4(goodDay("T", "some", "F")) must_== 0.0816
    // (b) P(R) and P(R | C, W) as sums over F, as in the authors' answer
    val pf = Map("T" -> 0.1, "F" -> 0.9)
    val pr = Map("T" -> 0.1, "F" -> 0.4)
    isClose(EnumerationAsk(r, Map.empty[RandomVariable[String], String], bn)("T"), List("T", "F").map(x => pr(x) * pf(x)).sum) must beTrue
    val pc = Map("T" -> 0.4, "F" -> 0.2)
    val pw = Map("T" -> 0.8, "F" -> 0.5) // P(W = false | F)
    isClose(EnumerationAsk(r, Map(c -> "some", w -> "F"), bn)("T"),
      List("T", "F").map(x => pf(x) * pr(x) * pc(x) * pw(x)).sum / List("T", "F").map(x => pf(x) * pc(x) * pw(x)).sum) must beTrue
  }

  def beCloseToList(expected: List[Double]): org.specs2.matcher.Matcher[List[Double]] =
    (actual: List[Double]) =>
      (actual.size == expected.size && actual.zip(expected).forall { case (x, y) => math.abs(x - y) < 1e-12 },
        s"$actual is not close to $expected")
}

object Exercises4e12Spec {

  def v(name: String): RandomVariable[Boolean] = RandomVariable.boolean(name)

  def bit(name: String): RandomVariable[Int] = RandomVariable[Int](name, List(0, 1))

  def yes(name: String): RandomVariable[String] = RandomVariable[String](name, List("T", "F"))

  def ev(pairs: (String, Boolean)*): Event[Boolean] = pairs.map { case (name, value) => (v(name), value) }.toMap

  /** The variables named by the letters of a string, e.g., "BC" for B and C. */
  def letters(s: String): List[String] = s.map(_.toString).toList

  def restrict(e: Event[Boolean], names: Seq[String]): Event[Boolean] = names.map(n => (v(n), e(v(n)))).toMap

  def cpt0(p: Double): Map[List[Boolean], Double] = Map(List.empty[Boolean] -> p)

  /** The table of a node with one parent: P(true | parent true) and P(true | parent false). */
  def cpt1(ifTrue: Double, ifFalse: Double): Map[List[Boolean], Double] = Map(List(true) -> ifTrue, List(false) -> ifFalse)

  def boolNet(specs: List[(String, List[String], Map[List[Boolean], Double])]): BayesNet[Boolean] =
    BayesNet(specs.map { case (name, parents, cpt) => BayesNode.boolean(v(name), parents.map(v), cpt) })

  def isClose(x: Double, y: Double): Boolean = math.abs(x - y) <= 1e-9 * math.max(math.abs(x), math.abs(y))

  def round4(x: Double): Double = math.round(x * 1e4) / 1e4

  def events[V](variables: List[RandomVariable[V]]): List[Event[V]] =
    Factor.assignments(variables).map(values => variables.zip(values).toMap)

  def prob[V](p: JointDistribution[V], e: Event[V]): Double = p.p(e)

  def cond[V](p: JointDistribution[V], event: Event[V], given: Event[V]): Double = p.p(event ++ given) / p.p(given)

  /** Whether lhs(e) = rhs(e) for every complete event e of p. */
  def holds(p: JointDistribution[Boolean], lhs: Event[Boolean] => Double, rhs: Event[Boolean] => Double): Boolean =
    events(p.variables).forall(e => isClose(lhs(e), rhs(e)))

  /** Whether x and y are independent given every value of the variables in z, by isIndependent on the slices of
    * the joint.
    */
  def independentGiven[V](p: JointDistribution[V], x: RandomVariable[V], y: RandomVariable[V], z: List[RandomVariable[V]]): Boolean =
    events(z).forall { given =>
      val slice = for {
        a <- x.domain
        b <- y.domain
      } yield (List(a, b), cond(p, Map(x -> a, y -> b), given))
      JointDistribution[V](List(x, y), slice.toMap).isIndependent(List(x, y))
    }

  /** The joint of a Bayesian network, the product of its CPTs. */
  def jointOf(bn: BayesNet[Boolean]): JointDistribution[Boolean] =
    JointDistribution[Boolean](bn.variables, events(bn.variables).map { e =>
      (bn.variables.map(e), bn.nodes.map(n => n.p(e(n.variable), e)).product)
    }.toMap)

  /** A joint over Boolean variables, the normalized product of a random positive factor for each scope (one scope
    * with all the variables, i.e., a generic joint, by default).
    */
  def randomJoint(names: List[String], random: Random, scopes: List[List[String]] = Nil): JointDistribution[Boolean] = {
    val variables = names.map(v)
    val factors = (if (scopes.isEmpty) List(names) else scopes).map { scope =>
      (scope.map(v), Factor.assignments(scope.map(v)).map(values => (values, 0.1 + 0.9 * random.nextDouble())).toMap)
    }
    val table = events(variables).map { e =>
      (variables.map(e), factors.map { case (scope, f) => f(scope.map(e)) }.product)
    }
    val total = table.map(_._2).sum
    JointDistribution[Boolean](variables, table.map { case (values, w) => (values, w / total) }.toMap)
  }

  /** A Bayesian network with the given variables and parents, and random CPTs. */
  def randomNet(specs: List[(String, List[String])], random: Random): BayesNet[Boolean] =
    boolNet(specs.map {
      case (name, parents) =>
        (name, parents, Factor.assignments(parents.map(v)).map(values => (values, 0.1 + 0.8 * random.nextDouble())).toMap)
    })
}
