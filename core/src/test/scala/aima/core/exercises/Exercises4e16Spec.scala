package aima.core.exercises

import aima.core.exercises.Exercises4e12Spec.{boolNet, cpt0, cpt1, ev, v}
import aima.core.probability._
import aima.core.probability.decision.DecisionNetwork
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises new in the 4th edition, chapter 16 (Making Simple Decisions), of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises4e16Spec extends Specification {
  import Exercises4e16Spec._

  // 4e/16/188-VALE
  "ch4e16_ex5: the expectimax tree of the cookie and the value of smelling it" in {
    val payoff = Map((true, true) -> -100.0, (true, false) -> 10.0, (false, true) -> 0.0, (false, false) -> 0.0)
    val chance = boolNet(List(("R", Nil, cpt0(0.1)), ("S", List("R"), cpt1(0.7, 0.2))))
    val cookie = DecisionNetwork[Boolean, Boolean](chance, List(true, false), List(v("R")), (a, s) => payoff((a, s(v("R")))))
    val tf     = List(true, false)
    // (a), (b) the expectimax tree: the chance nodes average the leaves with P(R)
    tf.forall { a =>
      close(cookie.expectedUtility(a, ev()), tf.map(r => EnumerationAsk(v("R"), ev(), chance)(r) * payoff((a, r))).sum)
    } must beTrue
    cookie.meu(ev()) must_== tf.map(cookie.expectedUtility(_, ev())).max
    // (c)-(e) the posterior by Bayes' rule, and the VPI from the MEU after each reading
    val smell = chance.node(v("S"))
    tf.forall { s =>
      close(EnumerationAsk(v("R"), ev("S" -> s), chance)(true),
        smell.p(s, ev("R" -> true)) * 0.1 / tf.map(r => smell.p(s, ev("R" -> r)) * (if (r) 0.1 else 0.9)).sum)
    } must beTrue
    val value = tf.map(s => EnumerationAsk(v("S"), ev(), chance)(s) * cookie.meu(ev("S" -> s))).sum - cookie.meu(ev())
    (close(cookie.vpi(v("S"), ev()), value) && value >= 0) must beTrue
    // observing R itself is worth at least as much as smelling
    cookie.vpi(v("R"), ev()) must beGreaterThanOrEqualTo(cookie.vpi(v("S"), ev()))
  }

  // 4e/16/HUNT
  "ch4e16_ex6: digging the sites by decreasing P(E_j) / C(E_j) is optimal" in {
    val random = new Random(6L)
    val n      = 5
    List.fill(30) {
      val weights = List.fill(n)(random.nextDouble())
      val p       = weights.map(_ / weights.sum)
      val c       = List.fill(n)(random.between(1.0, 10.0))
      val best    = (0 until n).toList.permutations.map(expectedCost(_, p, c)).min
      // the order of the treasure-hunt algorithm is optimal
      close(expectedCost((0 until n).toList.sortBy(j => -p(j) / c(j)), p, c), best)
    }.forall(identity) must beTrue
  }

  // 4e/16/188-DSEP
  "ch4e16_ex7: the nodes d-separated from the parents of the utility have VPI 0" in {
    val random = new Random(7L)
    def table(parents: Int): Map[List[Boolean], Double] =
      Factor.assignments(List.fill(parents)(v("parent"))).map(row => (row, random.between(0.1, 0.9))).toMap
    val utility = Factor.assignments(List.fill(3)(v("parent"))).map(row => (row, random.between(-10.0, 10.0))).toMap
    val chance = boolNet(List(("A", Nil, table(0)), ("B", List("A"), table(1)), ("C", List("A"), table(1)),
      ("D", Nil, table(0)), ("E", List("A", "D"), table(2))))
    val parents = List("B", "C")
    val decnet = DecisionNetwork[Boolean, Boolean](chance, List(true, false), parents.map(v),
      (a, s) => utility(List(a, s(v("B")), s(v("C")))))
    List(("D", ev()), ("E", ev("A" -> true)), ("A", ev("B" -> true, "C" -> false))).forall {
      case (x, e) =>
        chance.dSeparated(Set(v(x)), parents.map(v).filterNot(e.contains).toSet, e.keySet) && close(decnet.vpi(v(x), e), 0.0)
    } must beTrue
    // (b) with a constant utility every VPI is 0
    val flat = DecisionNetwork[Boolean, Boolean](chance, List(true, false), parents.map(v), (_, _) => 0.0)
    List("A", "B", "C", "D", "E").forall(x => close(flat.vpi(v(x), ev()), 0.0)) must beTrue
  }

  // 4e/16/188-MONT
  "ch4e16_ex9: the expected utilities of keeping and of switching after Monty opens k doors" in {
    val (n, k)       = (6, 2)
    val noOffer      = (0 until n).map(car => (if (car == 0) 1000.0 else 10.0) / n).sum
    val (keep, swap) = monty(n, k)
    // (b) keeping is worth what it was worth without the offer, and switching more
    (close(keep, noOffer) && swap > keep) must beTrue
    // (c) the value of the information is that of the best action after it
    (math.max(keep, swap) - noOffer) must beGreaterThan(0.0)
    // (d), (e) each door opened adds the same value, so its total grows linearly in d
    val gains = (1 until n).map(d => secondDoors(n, d) - secondDoors(n, d - 1))
    gains.forall(g => close(g, gains.head)) must beTrue
    // and the largest d worth its price d^3 is the one where the cube passes the value
    val worth = (0 until n).filter(d => d * gains.head >= math.pow(d.toDouble, 3.0))
    (worth.max + 1 until n).forall(d => d * gains.head < math.pow(d.toDouble, 3.0)) must beTrue
    close(gains.head, secondDoors(n, 1) - noOffer) must beTrue
  }
}

object Exercises4e16Spec {

  def close(x: Double, y: Double, tolerance: Double = 1e-9): Boolean = math.abs(x - y) <= tolerance

  /** The expected cost of digging the sites in order until the treasure is found. */
  def expectedCost(order: List[Int], p: List[Double], c: List[Double]): Double =
    order.foldLeft((0.0, 1.0)) { case ((total, left), j) => (total + left * c(j), left - p(j)) }._1

  /** By enumeration over the door of the car (my first choice is door 0, and Monty opens k goat doors among the
    * others, uniformly), the expected utilities of keeping and of switching to a uniformly chosen closed door, with
    * car 1000 and goat 10.
    */
  def monty(n: Int, k: Int): (Double, Double) = {
    val terms = for {
      car    <- (0 until n).toList
      opened = (1 until n).toList.filter(_ != car).combinations(k).toList
      doors  <- opened
    } yield {
      val weight = 1.0 / n / opened.size
      val closed = (1 until n).filterNot(doors.contains)
      (weight * (if (car == 0) 1000.0 else 10.0), weight * closed.map(d => (if (d == car) 1000.0 else 10.0) / closed.size).sum)
    }
    (terms.map(_._1).sum, terms.map(_._2).sum)
  }

  /** The expected utility of opening d more doors and keeping the best one seen. */
  def secondDoors(n: Int, d: Int): Double = (0 until n).map(car => (if (car <= d) 1000.0 else 10.0) / n).sum
}
