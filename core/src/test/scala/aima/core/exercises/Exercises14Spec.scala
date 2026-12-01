package aima.core.exercises

import aima.core.probability.BayesNetExamples._
import aima.core.probability._
import org.specs2.mutable.Specification

import scala.collection.mutable
import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises of chapter 14 (Probabilistic Reasoning) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises14Spec extends Specification {
  import Exercises14Spec._

  def close[V](d1: Distribution[V], d2: Distribution[V]): Boolean =
    d1.keySet == d2.keySet && d1.forall { case (v, p) => math.abs(p - d2(v)) < 1e-9 }

  def coinPosterior(bias: List[Double] = List(0.2, 0.6, 0.8)): (Distribution[String], Distribution[String]) = {
    val coin  = RandomVariable("Coin", List("a", "b", "c"))
    val flips = (1 to 3).toList.map(i => RandomVariable(s"X$i", List("H", "T")))
    val heads = List("a", "b", "c").zip(bias).toMap
    val bn = BayesNet[String](
      BayesNode[String](coin, Nil, Map(List.empty[String] -> Map("a" -> 1.0 / 3, "b" -> 1.0 / 3, "c" -> 1.0 / 3))) ::
        flips.map { x =>
          BayesNode[String](x, List(coin), heads.map { case (c, p) => List(c) -> Map("H" -> p, "T" -> (1 - p)) })
        }
    )
    val e: Event[String] = Map(flips(0) -> "H", flips(1) -> "H", flips(2) -> "T")
    (EnumerationAsk(coin, e, bn), EliminationAsk(coin, e, bn))
  }

  def mostLikelyCoin(): String = {
    val likelihood = Map("a" -> 0.2, "b" -> 0.6, "c" -> 0.8).map { case (c, p) => c -> p * p * (1 - p) }
    likelihood.maxBy(_._2)._1
  }

  // 14-Probabilistic-Reasoning/ex_1
  "ch14_ex1: enumeration and elimination agree that coin b is the most likely after two heads and a tail" in {
    val (enumerated, eliminated) = coinPosterior()
    close(enumerated, eliminated) must beTrue
    enumerated.maxBy(_._2)._1 must beEqualTo(mostLikelyCoin())
    mostLikelyCoin() must beEqualTo("b")
    // as in the community answer
    List("a", "b", "c").map(c => math.round(enumerated(c) * 1000)) must beEqualTo(List(105L, 474L, 421L))
  }

  // 14-Probabilistic-Reasoning/ex_2
  "ch14_ex2: enumeration and elimination agree that coin b is the most likely after two heads and a tail" in {
    val (enumerated, eliminated) = coinPosterior()
    close(enumerated, eliminated) must beTrue
    enumerated.maxBy(_._2)._1 must beEqualTo(mostLikelyCoin())
    // as in the community answer, with the coins of bias 0.3, 0.6 and 0.75
    val (other, _) = coinPosterior(List(0.3, 0.6, 0.75))
    other.maxBy(_._2)._1 must beEqualTo("b")
    List("a", "b", "c").map(c => math.round(other(c) * 1000)) must beEqualTo(List(181L, 414L, 405L))
  }

  // 14-Probabilistic-Reasoning/ex_3
  "ch14_ex3: on X -> Y -> Z the query P(Z | y) returns the CPT entry of Z" in {
    val random = new Random(143L)
    List.fill(10) {
      val (x, y, z)  = (RandomVariable.boolean("X"), RandomVariable.boolean("Y"), RandomVariable.boolean("Z"))
      val List(px, pyT, pyF, pzT, pzF) = List.fill(5)(random.nextDouble())
      val bn = BayesNet(
        List(
          BayesNode.boolean(x, Nil, Map(List.empty[Boolean] -> px)),
          BayesNode.boolean(y, List(x), Map(List(true) -> pyT, List(false) -> pyF)),
          BayesNode.boolean(z, List(y), Map(List(true) -> pzT, List(false) -> pzF))
        )
      )
      math.abs(EnumerationAsk(z, Map(y -> true), bn)(true) - pzT) < 1e-12 &&
      math.abs(EnumerationAsk(z, Map(y -> false), bn)(true) - pzF) < 1e-12
    }.forall(identity) must beTrue
  }

  // 14-Probabilistic-Reasoning/ex_5
  "ch14_ex5: Burglary is independent of Earthquake, but not given Alarm" in {
    val prior = EnumerationAsk(burglary, Map.empty[RandomVariable[Boolean], Boolean], burglaryNetwork)(true)
    EnumerationAsk(burglary, Map(earthquake -> true), burglaryNetwork)(true) must beCloseTo(prior, 1e-12)
    val givenAlarm = EnumerationAsk(burglary, Map(alarm -> true), burglaryNetwork)(true)
    val givenBoth  = EnumerationAsk(burglary, Map(alarm -> true, earthquake -> true), burglaryNetwork)(true)
    math.abs(givenAlarm - givenBoth) must beGreaterThan(0.1)
    // as in the community answer
    val quake = EnumerationAsk(earthquake, Map(alarm -> true), burglaryNetwork)(true)
    List(givenAlarm, quake, givenBoth).map(p => math.round(p * 10000)) must beEqualTo(List(3736L, 2310L, 33L))
    val all = EnumerationAsk.enumerateAll(burglaryNetwork.nodes, Map(alarm -> true, burglary -> true, earthquake -> true))
    math.round(all / EnumerationAsk.enumerateAll(burglaryNetwork.nodes, Map(alarm -> true)) * 100000) must beEqualTo(76L)
  }

  // 14-Probabilistic-Reasoning/ex_15
  "ch14_ex15: enumeration and elimination agree on P(N | M1 = 2, M2 = 2) in the telescope network" in {
    val (e, f) = (0.1, 0.01)
    val n      = RandomVariable("N", List(1, 2, 3))
    val focus  = List(1, 2).map(i => RandomVariable(s"F$i", List(1, 0)))
    val counts = List(1, 2).map(i => RandomVariable(s"M$i", List(0, 1, 2, 3, 4)))
    // in focus, the count is exact with probability 1 - e and off by one with probability e / 2 each way;
    // out of focus, the telescope undercounts by three or more stars, i.e., sees none for N <= 3
    def measure(stars: Int, outOfFocus: Int): Distribution[Int] =
      if (outOfFocus == 1) Map(0 -> 1.0)
      else Map(stars -> (1 - e), (stars - 1) -> e / 2, (stars + 1) -> e / 2)
    val table: Map[List[Int], Distribution[Int]] =
      (for { o <- List(0, 1); s <- List(1, 2, 3) } yield List(o, s) -> measure(s, o)).toMap
    val bn = BayesNet[Int](
      List(
        BayesNode[Int](n, Nil, Map(List.empty[Int] -> Map(1 -> 1.0 / 3, 2 -> 1.0 / 3, 3 -> 1.0 / 3))),
        BayesNode[Int](focus(0), Nil, Map(List.empty[Int] -> Map(1 -> f, 0 -> (1 - f)))),
        BayesNode[Int](focus(1), Nil, Map(List.empty[Int] -> Map(1 -> f, 0 -> (1 - f)))),
        BayesNode[Int](counts(0), List(focus(0), n), table),
        BayesNode[Int](counts(1), List(focus(1), n), table)
      )
    )
    val evidence: Event[Int] = Map(counts(0) -> 2, counts(1) -> 2)
    val enumerated           = EnumerationAsk(n, evidence, bn)
    close(enumerated, EliminationAsk(n, evidence, bn)) must beTrue
    enumerated.maxBy(_._2)._1 must beEqualTo(2)
    enumerated.values.sum must beCloseTo(1.0, 1e-12)
    // as in the community answer: <(e/2)^2, (1 - e)^2, (e/2)^2> normalized, with e = 0.1
    enumerated(2) must beCloseTo(0.81 / (0.81 + 2 * 0.0025), 1e-12)
    List(1, 2, 3).map(k => math.round(enumerated(k) * 10000)) must beEqualTo(List(31L, 9939L, 31L))
  }

  // 14-Probabilistic-Reasoning/ex_16
  "ch14_ex16: the joint entry of the politics network is the product of its CPT entries, and P(J | b, i, m) agrees" in {
    politics() must beTrue
  }

  // 14-Probabilistic-Reasoning/ex_17
  "ch14_ex17: the joint entry of the politics network is the product of its CPT entries, and P(J | b, i, m) agrees" in {
    politics() must beTrue
    // as in the community answer: 0 and 0.81, and G independent of B and M given ~I
    val List(b, i, m, g, j) = politicsVariables
    Exercises14Partial.fullJoint(politicsNet, Map(b -> true, i -> true, m -> true, g -> false, j -> true)) must beEqualTo(0.0)
    EnumerationAsk(j, Map(b -> true, i -> true, m -> true), politicsNet)(true) must beCloseTo(0.81, 1e-12)
    (for { bv <- List(true, false); mv <- List(true, false) } yield
      EnumerationAsk(g, Map(b -> bv, i -> false, m -> mv), politicsNet)(true)).forall(_ == 0.0) must beTrue
  }

  // 14-Probabilistic-Reasoning/ex_18
  "ch14_ex18: elimination equals enumeration, and on chains it reads the CPTs linearly many times" in {
    val e: Event[Boolean] = Map(johnCalls -> true, maryCalls -> true)
    close(EliminationAsk(burglary, e, burglaryNetwork), EnumerationAsk(burglary, e, burglaryNetwork)) must beTrue
    EnumerationAsk(burglary, e, burglaryNetwork)(true) must beCloseTo(0.284, 1e-3)
    math.round(EliminationAsk(burglary, e, burglaryNetwork)(true) * 1000) must beEqualTo(284L) // as in the community answer
    val counts = List(5, 10, 15).map { n =>
      val (bn, first, last, counter) = chain(n)
      val evidence: Event[Boolean]   = Map(last -> true)
      counter(0) = 0
      val enumerated = EnumerationAsk(first, evidence, bn)
      val enumerations = counter(0)
      counter(0) = 0
      val eliminated = EliminationAsk(first, evidence, bn)
      (close(enumerated, eliminated), enumerations, counter(0))
    }
    counts.forall(_._1) must beTrue
    val List(e5, e10, e15) = counts.map(_._2)
    val List(v5, v10, v15) = counts.map(_._3)
    (e15.toDouble / e10) must beGreaterThan(10.0)
    (e10.toDouble / e5) must beGreaterThan(10.0)
    (v15 - v10) must beEqualTo(v10 - v5)
  }

  // 14-Probabilistic-Reasoning/ex_21
  "ch14_ex21: the stationary distribution of the Gibbs chain over Cloudy and Rain gives the posterior of Rain" in {
    val e: Event[Boolean] = Map(sprinkler -> true, wetGrass -> true)
    val states            = for { c <- List(true, false); r <- List(true, false) } yield (c, r)
    // q((c, r) -> (c', r')): Cloudy or Rain is chosen with probability 1/2 and sampled from its Markov blanket
    def q(from: (Boolean, Boolean), to: (Boolean, Boolean)): Double = {
      val (c, r)   = from
      val (c2, r2) = to
      val cloudyMove =
        if (r2 == r) 0.5 * EnumerationAsk(cloudy, e ++ Map(rain -> r), sprinklerNetwork)(c2) else 0.0
      val rainMove =
        if (c2 == c) 0.5 * EnumerationAsk(rain, e ++ Map(cloudy -> c), sprinklerNetwork)(r2) else 0.0
      cloudyMove + rainMove
    }
    val matrix = states.map(from => states.map(to => q(from, to)))
    matrix.forall(row => math.abs(row.sum - 1.0) < 1e-12) must beTrue
    val stationary = (1 to 500).foldLeft(List.fill(4)(0.25)) { (pi, _) =>
      states.indices.toList.map(j => states.indices.map(i => pi(i) * matrix(i)(j)).sum)
    }
    val rainMarginal = states.zip(stationary).collect { case ((_, true), p) => p }.sum
    rainMarginal must beCloseTo(EnumerationAsk(rain, e, sprinklerNetwork)(true), 1e-9)
    // as in the community answer
    val table = List(List(0.6296, 0.0926, 0.2778, 0.0), List(0.4074, 0.1164, 0.0, 0.4762), List(0.2222, 0.0, 0.3856, 0.3922),
      List(0.0, 0.0238, 0.1078, 0.8683))
    matrix.flatten.zip(table.flatten).forall { case (a, b) => math.abs(a - b) < 1e-4 } must beTrue
    stationary.zip(List(0.1424, 0.0324, 0.1780, 0.6472)).forall { case (a, b) => math.abs(a - b) < 1e-4 } must beTrue
    math.round(rainMarginal * 10000) must beEqualTo(3204L)
  }

  import Exercises14Partial._

  // 14-Probabilistic-Reasoning/ex_4
  "ch14_ex4: reversing the arc X -> Y keeps the joint distribution and does not reduce the parameters" in {
    val random = new Random(144L)
    val List(u, v, w, x, y) = List("U", "V", "W", "X", "Y").map(RandomVariable.boolean)
    List.fill(5) {
      def r(): Double = 0.05 + 0.9 * random.nextDouble()
      val (pu, pv, pw) = (r(), r(), r())
      val px           = cptOf(2)(_ => r())
      val py           = cptOf(3)(_ => r())
      def pX(xv: Boolean, uv: Boolean, vv: Boolean): Double = if (xv) px(List(uv, vv)) else 1 - px(List(uv, vv))
      def pY(yv: Boolean, xv: Boolean, vv: Boolean, wv: Boolean): Double =
        if (yv) py(List(xv, vv, wv)) else 1 - py(List(xv, vv, wv))
      val net = BayesNet(List(root(u, pu), root(v, pv), root(w, pw), BayesNode.boolean(x, List(u, v), px),
        BayesNode.boolean(y, List(x, v, w), py)))
      // P(Y | U, V, W) = sum over x of P(Y | x, V, W) P(x | U, V), and P(X | U, V, W, Y) by Bayes' rule
      val newY = cptOf(3) { case List(uv, vv, wv) => List(true, false).map(xv => pY(true, xv, vv, wv) * pX(xv, uv, vv)).sum; case _ => 0.0 }
      val newX = cptOf(4) {
        case List(uv, vv, wv, yv) =>
          pY(yv, true, vv, wv) * pX(true, uv, vv) / List(true, false).map(xv => pY(yv, xv, vv, wv) * pX(xv, uv, vv)).sum
        case _ => 0.0
      }
      val reversed = BayesNet(List(root(u, pu), root(v, pv), root(w, pw), BayesNode.boolean(y, List(u, v, w), newY),
        BayesNode.boolean(x, List(u, v, w, y), newX)))
      val sameJoint = rows(5).forall { row =>
        val e: Event[Boolean] = List(u, v, w, x, y).zip(row).toMap
        math.abs(fullJoint(reversed, e) - fullJoint(net, e)) < 1e-12
      }
      sameJoint && reversed.nodes.map(_.cpt.size).sum >= net.nodes.map(_.cpt.size).sum &&
      // as in the community answer
      (net.nodes.map(_.cpt.size).sum, reversed.nodes.map(_.cpt.size).sum) == ((15, 27))
    }.forall(b => b) must beTrue
  }

  // 14-Probabilistic-Reasoning/ex_6
  "ch14_ex6: given the Markov blanket of Y, observing Y changes no other posterior" in {
    val List(a, b, y, c, d) = List("A", "B", "Y", "C", "D").map(RandomVariable.boolean)
    val pc  = Map(List(true, true) -> 0.9, List(true, false) -> 0.6, List(false, true) -> 0.3, List(false, false) -> 0.05)
    val pyb = Map(true -> 0.7, false -> 0.2)
    val net = BayesNet(List(root(a, 0.4), BayesNode.boolean(b, List(a), Map(List(true) -> 0.8, List(false) -> 0.3)),
      root(d, 0.5), BayesNode.boolean(y, List(b), Map(List(true) -> 0.7, List(false) -> 0.2)), BayesNode.boolean(c, List(y, d), pc)))
    // the same network with Y summed out, where C depends on B and D
    val cWithoutY = cptOf(2) {
      case List(bv, dv) => List(true, false).map(yv => (if (yv) pyb(bv) else 1 - pyb(bv)) * pc(List(yv, dv))).sum
      case _            => 0.0
    }
    val without = BayesNet(List(root(a, 0.4), BayesNode.boolean(b, List(a), Map(List(true) -> 0.8, List(false) -> 0.3)),
      root(d, 0.5), BayesNode.boolean(c, List(b, d), cWithoutY)))
    rows(3).forall {
      case List(bv, cv, dv) =>
        val blanket: Event[Boolean] = Map(b -> bv, c -> cv, d -> dv)
        val pa = EnumerationAsk(a, blanket, net)(true)
        List(EnumerationAsk(a, blanket + (y -> true), net)(true), EnumerationAsk(a, blanket + (y -> false), net)(true),
          EnumerationAsk(a, blanket, without)(true)).forall(p => math.abs(p - pa) < 1e-12)
      case _ => false
    } must beTrue
  }

  // 14-Probabilistic-Reasoning/ex_7
  "ch14_ex7: the gene of the child follows the map of q, whose equilibrium is q = 1/2" in {
    val m = 0.05
    val List(gf, gm, gc) = List("Gf", "Gm", "Gc").map(RandomVariable.boolean)
    val child = cptOf(2) {
      case List(f, mo) => 0.5 * (if (f) 1 - m else m) + 0.5 * (if (mo) 1 - m else m)
      case _           => 0.0
    }
    def net(q: Double) = BayesNet(List(root(gf, q), root(gm, q), BayesNode.boolean(gc, List(gf, gm), child)))
    def map(q: Double): Double = q * q * (1 - m) + 2 * q * (1 - q) * 0.5 + (1 - q) * (1 - q) * m
    val none: Event[Boolean] = Map.empty
    List(0.1, 0.3, 0.5, 0.9).forall(q => math.abs(EnumerationAsk(gc, none, net(q))(true) - map(q)) < 1e-12) must beTrue
    map(0.5) must beCloseTo(0.5, 1e-12)
    // as in the community answer
    List(0.1, 0.5, 0.8).map(q => math.round(EnumerationAsk(gc, none, net(q))(true) * 100)) must beEqualTo(List(14L, 50L, 77L))
  }

  // 14-Probabilistic-Reasoning/ex_10
  "ch14_ex10: the noisy-OR network equals the deterministic one with inhibition variables" in {
    val causes  = List("Cold", "Flu", "Malaria").map(RandomVariable.boolean)
    val inhibit = List(0.6, 0.2, 0.1)
    val priors  = List(0.3, 0.1, 0.02)
    val fever   = RandomVariable.boolean("Fever")
    val noisy = BayesNet(causes.zip(priors).map { case (v, p) => root(v, p) } :+
      BayesNode.boolean(fever, causes, cptOf(3)(vs => 1 - vs.zip(inhibit).map { case (on, q) => if (on) q else 1.0 }.product)))
    val inhibitors = causes.map(v => RandomVariable.boolean("I" + v.name))
    val effects    = causes.map(v => RandomVariable.boolean("Z" + v.name))
    val det = BayesNet(
      causes.zip(priors).map { case (v, p) => root(v, p) } ++ inhibitors.zip(inhibit).map { case (v, p) => root(v, p) } ++
        causes.indices.map(i => BayesNode.boolean(effects(i), List(causes(i), inhibitors(i)), cptOf(2) {
          case List(on, inhibited) => if (on && !inhibited) 1.0 else 0.0
          case _                   => 0.0
        })) :+
        BayesNode.boolean(fever, effects, cptOf(3)(vs => if (vs.contains(true)) 1.0 else 0.0))
    )
    (for {
      f <- List(true, false)
      q <- causes
      others = causes.filterNot(_ == q)
      e <- List(Map.empty[RandomVariable[Boolean], Boolean]) ++ rows(2).map(r => others.zip(r).toMap)
    } yield math.abs(EnumerationAsk(q, e + (fever -> f), det)(true) - EnumerationAsk(q, e + (fever -> f), noisy)(true)) < 1e-12)
      .forall(b => b) must beTrue
    // as in the community answer: inhibitor roots I_C and deterministic E_C = C & ~I_C
    rows(3).forall { vs =>
      val e: Event[Boolean] = causes.zip(vs).toMap
      math.abs(EnumerationAsk(fever, e, det)(true) - EnumerationAsk(fever, e, noisy)(true)) < 1e-12
    } must beTrue
    EnumerationAsk(fever, Map(causes(0) -> true, causes(1) -> true, causes(2) -> false), det)(true) must beCloseTo(0.88, 1e-12)
  }

  // 14-Probabilistic-Reasoning/ex_11
  "ch14_ex11: samples of a two-node linear Gaussian network have the analytic covariances" in {
    val (mu1, s1, a, b, s2) = (1.0, 2.0, 0.5, -1.0, 1.0)
    val random  = new Random(1411L)
    val samples = List.fill(40000) {
      val x1 = mu1 + s1 * random.nextGaussian()
      (x1, a * x1 + b + s2 * random.nextGaussian())
    }
    def mean(v: List[Double]): Double = v.sum / v.size
    def cov(p: List[Double], q: List[Double]): Double = {
      val (mp, mq) = (mean(p), mean(q))
      p.zip(q).map { case (x, y) => (x - mp) * (y - mq) }.sum / (p.size - 1)
    }
    val (xs, ys) = samples.unzip
    cov(xs, xs) must beCloseTo(s1 * s1, 0.15)
    cov(xs, ys) must beCloseTo(a * s1 * s1, 0.1)
    cov(ys, ys) must beCloseTo(a * a * s1 * s1 + s2 * s2, 0.1)
    // as in the community answer
    List(List(s1 * s1, a * s1 * s1), List(a * s1 * s1, a * a * s1 * s1 + s2 * s2)) must
      beEqualTo(List(List(4.0, 2.0), List(2.0, 2.0)))
  }

  // 14-Probabilistic-Reasoning/ex_9
  "ch14_ex9: the car network has 8 Boolean variables, 255 joint parameters against 20, and Starts is a noisy-AND" in {
    val parents = Map(
      "IcyWeather" -> Nil, "Gas" -> Nil, "Battery" -> List("IcyWeather"), "StarterMotor" -> List("IcyWeather"),
      "Radio" -> List("Battery"), "Ignition" -> List("Battery"), "Starts" -> List("Ignition", "Gas", "StarterMotor"),
      "Moves" -> List("Starts")
    )
    (parents.size, (1 << parents.size) - 1) must beEqualTo((8, 255)) // as in the community answer
    parents.values.map(ps => 1 << ps.size).sum must beEqualTo(20) // as in the community answer
    // Starts is a noisy-AND with r = 0.99, q_Ignition = q_Gas = 0 and q_StarterMotor = 0.1 / 0.99
    val starts = cptOf(3) {
      case List(true, true, true)  => 0.99
      case List(true, true, false) => 0.10
      case _                       => 0.0
    }
    val q = List(0.0, 0.0, 0.1 / 0.99)
    rows(3).forall(vs => math.abs(starts(vs) - 0.99 * vs.zip(q).collect { case (false, qi) => qi }.product) < 1e-12) must
      beTrue
  }

  // 14-Probabilistic-Reasoning/ex_13
  "ch14_ex13: the nuclear alarm network gives the same P(T | a, not FA, not FG) by enumeration and elimination" in {
    val (x, y) = (0.95, 0.4)
    val List(t, fg, fa, g, alarm) = List("T", "FG", "FA", "G", "A").map(RandomVariable.boolean)
    val net = BayesNet(List(
      root(t, 0.1),
      BayesNode.boolean(fg, List(t), Map(List(true) -> 0.3, List(false) -> 0.05)),
      root(fa, 0.02),
      BayesNode.boolean(g, List(t, fg), cptOf(2) {
        case List(tv, fgv) => if (tv) (if (fgv) y else x) else 1 - (if (fgv) y else x)
        case _             => 0.0
      }),
      BayesNode.boolean(alarm, List(g, fa), cptOf(2) {
        case List(gv, fav) => if (!fav && gv) 1.0 else 0.0
        case _             => 0.0
      })
    ))
    val e: Event[Boolean] = Map(alarm -> true, fa -> false, fg -> false)
    val enumerated        = EnumerationAsk(t, e, net)(true)
    EliminationAsk(t, e, net)(true) must beCloseTo(enumerated, 1e-12)
    val (high, normal) = (0.1 * (1 - 0.3) * x, 0.9 * (1 - 0.05) * (1 - x))
    enumerated must beCloseTo(high / (high + normal), 1e-12)
    // as in the community answer, with P(T) = 0.05 and FG depending on T: y does not appear in the posterior
    def alarmNet(yFaulty: Double): BayesNet[Boolean] = BayesNet(List(
      root(t, 0.05),
      BayesNode.boolean(fg, List(t), Map(List(true) -> 0.3, List(false) -> 0.01)),
      root(fa, 0.02),
      BayesNode.boolean(g, List(t, fg), cptOf(2) {
        case List(tv, fgv) => if (tv) (if (fgv) yFaulty else x) else 1 - (if (fgv) yFaulty else x)
        case _             => 0.0
      }),
      BayesNode.boolean(alarm, List(g, fa), cptOf(2) {
        case List(gv, fav) => if (!fav && gv) 1.0 else 0.0
        case _             => 0.0
      })
    ))
    val expected = 0.05 * 0.7 * x / (0.05 * 0.7 * x + 0.95 * 0.99 * (1 - x))
    EnumerationAsk(t, e, alarmNet(y))(true) must beCloseTo(expected, 1e-12)
    EnumerationAsk(t, e, alarmNet(0.9))(true) must beCloseTo(expected, 1e-12)
  }

  // 14-Probabilistic-Reasoning/ex_14
  "ch14_ex14: the CPT of a telescope sums to 1, and M1 = 1, M2 = 3 rule out N = 1 and N = 3" in {
    val (e, f) = (0.05, 0.01)
    val n      = RandomVariable("N", List(1, 2, 3))
    val focus  = List(1, 2).map(i => RandomVariable(s"F$i", List(1, 0)))
    val counts = List(1, 2).map(i => RandomVariable(s"M$i", List(0, 1, 2, 3, 4)))
    val mTable: Map[List[Int], Distribution[Int]] = (for { o <- List(0, 1); s <- List(1, 2, 3) } yield List(o, s) -> {
      if (o == 1) Map(0 -> 1.0) else Map(s -> (1 - 2 * e), (s - 1) -> e, (s + 1) -> e)
    }).toMap
    val bn = BayesNet[Int](List(
      BayesNode[Int](n, Nil, Map(List.empty[Int] -> Map(1 -> 1.0 / 3, 2 -> 1.0 / 3, 3 -> 1.0 / 3))),
      BayesNode[Int](focus(0), Nil, Map(List.empty[Int] -> Map(1 -> f, 0 -> (1 - f)))),
      BayesNode[Int](focus(1), Nil, Map(List.empty[Int] -> Map(1 -> f, 0 -> (1 - f)))),
      BayesNode[Int](counts(0), List(focus(0), n), mTable),
      BayesNode[Int](counts(1), List(focus(1), n), mTable)
    ))
    List(1, 2, 3).forall { stars =>
      val pm = EnumerationAsk(counts(0), Map(n -> stars), bn)
      math.abs(pm.values.sum - 1) < 1e-12 && math.abs(pm(0) - (f + (if (stars == 1) (1 - f) * e else 0.0))) < 1e-12
    } must beTrue
    val posterior = EnumerationAsk(n, Map(counts(0) -> 1, counts(1) -> 3), bn)
    posterior(1) must beCloseTo(0.0, 1e-15)
    posterior(3) must beCloseTo(0.0, 1e-15)
    posterior(2) must beCloseTo(1.0, 1e-12)
    // as in the community answer: the table of P(M1 | N), with e/2 for each direction of error, on the telescopes of
    // exercise 14.15 (e = 0.1, f = 0.05), out of focus seeing no star
    val (e2, f2) = (0.1, 0.05)
    val halfTable: Map[List[Int], Distribution[Int]] = (for { o <- List(0, 1); s <- List(1, 2, 3) } yield List(o, s) -> {
      (0 to 4).map(m => m -> (if (o == 1) (if (m == 0) 1.0 else 0.0) else if (m == s) 1 - e2 else if (math.abs(m - s) == 1) e2 / 2 else 0.0)).toMap
    }).toMap
    val half = BayesNet[Int](List(
      BayesNode[Int](n, Nil, Map(List.empty[Int] -> Map(1 -> 1.0 / 3, 2 -> 1.0 / 3, 3 -> 1.0 / 3))),
      BayesNode[Int](focus(0), Nil, Map(List.empty[Int] -> Map(1 -> f2, 0 -> (1 - f2)))),
      BayesNode[Int](focus(1), Nil, Map(List.empty[Int] -> Map(1 -> f2, 0 -> (1 - f2)))),
      BayesNode[Int](counts(0), List(focus(0), n), halfTable),
      BayesNode[Int](counts(1), List(focus(1), n), halfTable)
    ))
    val expectedTable = Map(
      1 -> List(f2 + e2 / 2 * (1 - f2), (1 - e2) * (1 - f2), e2 / 2 * (1 - f2), 0.0, 0.0),
      2 -> List(f2, e2 / 2 * (1 - f2), (1 - e2) * (1 - f2), e2 / 2 * (1 - f2), 0.0),
      3 -> List(f2, 0.0, e2 / 2 * (1 - f2), (1 - e2) * (1 - f2), e2 / 2 * (1 - f2))
    )
    expectedTable.forall {
      case (stars, row) =>
        val pm = EnumerationAsk(counts(0), Map(n -> stars), half)
        row.indices.forall(m => math.abs(pm.getOrElse(m, 0.0) - row(m)) < 1e-12)
    } must beTrue
    // as in the community answer: the numbers of stars compatible with M1 = 1 and M2 = 3
    def possible(stars: Int, m: Int): Boolean = math.abs(m - stars) <= 1 || (if (stars <= 3) m == 0 else m <= stars - 3)
    (0 to 10).filter(k => possible(k, 1) && possible(k, 3)).toList must beEqualTo(List(2, 4, 6, 7, 8, 9, 10))
  }

  // 14-Probabilistic-Reasoning/ex_19
  "ch14_ex19: a 3-SAT instance as a Bayesian network: 2^n P(S) is its number of models" in {
    val instances = List(
      List(List("A", "B", "~C"), List("~A", "C", "D"), List("B", "~D", "C")),
      List(List("A", "A", "A"), List("~A", "~A", "~A"), List("B", "C", "D")),
      List(List("A", "B", "C"), List("~A", "~B", "C"), List("A", "~B", "~C"), List("~A", "B", "~C"))
    )
    def literal(s: String): (String, Boolean) = if (s.startsWith("~")) (s.drop(1), false) else (s, true)
    instances.forall { clauses =>
      val symbols   = clauses.flatten.map(literal(_)._1).distinct.sorted
      val variables = symbols.map(s => s -> RandomVariable.boolean(s)).toMap
      val clauseNodes = clauses.zipWithIndex.map {
        case (clause, j) =>
          val vars = clause.map(literal(_)._1).distinct
          BayesNode.boolean(RandomVariable.boolean(s"C$j"), vars.map(variables), cptOf(vars.size) { vs =>
            if (clause.exists { l => val (s, positive) = literal(l); vs(vars.indexOf(s)) == positive }) 1.0 else 0.0
          })
      }
      val sat = RandomVariable.boolean("S")
      val net = BayesNet(symbols.map(s => root(variables(s), 0.5)) ++ clauseNodes :+
        BayesNode.boolean(sat, clauseNodes.map(_.variable), cptOf(clauses.size)(vs => if (vs.forall(b => b)) 1.0 else 0.0)))
      val ps = EnumerationAsk.enumerateAll(net.nodes, Map(sat -> true))
      val models = rows(symbols.size).count { vs =>
        clauses.forall(_.exists { l => val (s, positive) = literal(l); vs(symbols.indexOf(s)) == positive })
      }
      math.abs(ps * math.pow(2, symbols.size.toDouble) - models) < 1e-9 && (ps > 0) == (models > 0)
    } must beTrue
  }

  // 14-Probabilistic-Reasoning/ex_20
  "ch14_ex20: sampling by the cumulative distribution and by an alias table matches the distribution" in {
    // as in the community answer
    val (prob4, alias4) = aliasTable(Vector(0.1, 0.4, 0.2, 0.3))
    prob4.zip(List(0.4, 1.0, 0.8, 0.4)).forall { case (a, b) => math.abs(a - b) < 1e-12 } must beTrue
    alias4 must beEqualTo(Vector(3, 1, 3, 1))
    val p      = Vector(0.1, 0.25, 0.05, 0.4, 0.2)
    val random = new Random(1420L)
    val cdf    = p.scanLeft(0.0)(_ + _).drop(1)
    def byCdf(): Int = {
      val u = random.nextDouble()
      cdf.indexWhere(_ > u) match {
        case -1 => p.size - 1
        case i  => i
      }
    }
    val (prob, alias) = aliasTable(p)
    def byAlias(): Int = {
      val i = random.nextInt(p.size)
      if (random.nextDouble() < prob(i)) i else alias(i)
    }
    List(() => byCdf(), () => byAlias()).forall { sample =>
      val counts = List.fill(40000)(sample()).groupMapReduce(identity)(_ => 1)(_ + _)
      p.indices.forall(i => math.abs(counts.getOrElse(i, 0) / 40000.0 - p(i)) < 0.015)
    } must beTrue
  }

  // 14-Probabilistic-Reasoning/ex_24
  "ch14_ex24: the third match given that A beats B and draws with C, exactly and by Gibbs sampling" in {
    val qualities = List("0", "1", "2", "3")
    val outcomes  = List("win", "draw", "loss")
    val List(qa, qb, qc) = List("A", "B", "C").map(RandomVariable(_, qualities))
    val List(ab, ac, bc) = List("AB", "AC", "BC").map(RandomVariable(_, outcomes))
    val matchTable: Map[List[String], Distribution[String]] = (for { x <- qualities; y <- qualities } yield {
      val d = x.toInt - y.toInt
      val (pw, pl) = (0.3 + 0.1 * d, 0.3 - 0.1 * d)
      List(x, y) -> Map("win" -> pw, "draw" -> (1 - pw - pl), "loss" -> pl)
    }).toMap
    val prior: Map[List[String], Distribution[String]] = Map(List.empty[String] -> qualities.map(_ -> 0.25).toMap)
    val net = BayesNet[String](List(
      BayesNode[String](qa, Nil, prior), BayesNode[String](qb, Nil, prior), BayesNode[String](qc, Nil, prior),
      BayesNode[String](ab, List(qa, qb), matchTable), BayesNode[String](ac, List(qa, qc), matchTable),
      BayesNode[String](bc, List(qb, qc), matchTable)
    ))
    val e: Event[String] = Map(ab -> "win", ac -> "draw")
    val exact            = EnumerationAsk(bc, e, net)
    exact.values.sum must beCloseTo(1.0, 1e-12)
    EliminationAsk(bc, e, net)("loss") must beCloseTo(exact("loss"), 1e-12)
    exact("loss") must beGreaterThan(exact("win"))
    val gibbs = GibbsAsk(bc, e, net, 20000, new Random(24L))
    outcomes.forall(o => math.abs(gibbs.getOrElse(o, 0.0) - exact(o)) < 0.03) must beTrue
    // as in the community answer: its table of P(win | d), with P(loss | d) = P(win | -d)
    val win = Map(-3 -> 0.05, -2 -> 0.1, -1 -> 0.2, 0 -> 0.35, 1 -> 0.5, 2 -> 0.7, 3 -> 0.85)
    val answerTable: Map[List[String], Distribution[String]] = (for { x <- qualities; y <- qualities } yield {
      val d = x.toInt - y.toInt
      List(x, y) -> Map("win" -> win(d), "draw" -> (1 - win(d) - win(-d)), "loss" -> win(-d))
    }).toMap
    val answerNet = BayesNet[String](List(
      BayesNode[String](qa, Nil, prior), BayesNode[String](qb, Nil, prior), BayesNode[String](qc, Nil, prior),
      BayesNode[String](ab, List(qa, qb), answerTable), BayesNode[String](ac, List(qa, qc), answerTable),
      BayesNode[String](bc, List(qb, qc), answerTable)
    ))
    val answer = EnumerationAsk(bc, e, answerNet)
    outcomes.map(o => math.round(answer(o) * 1000)) must beEqualTo(List(290L, 251L, 460L))
    List(qa, qb, qc).map(v => math.round(qualities.map(q => q.toInt * EnumerationAsk(v, e, answerNet)(q)).sum * 100)) must
      beEqualTo(List(194L, 102L, 161L))
  }
}

object Exercises14Spec {

  /** A table that counts its lookups, to count the work of the inference algorithms. */
  final class CountingMap[K, W](underlying: Map[K, W], counter: Array[Int])
      extends scala.collection.immutable.AbstractMap[K, W] {
    def get(key: K): Option[W] = {
      counter(0) += 1
      underlying.get(key)
    }
    def iterator: Iterator[(K, W)]                         = underlying.iterator
    def removed(key: K): Map[K, W]                         = underlying.removed(key)
    def updated[W1 >: W](key: K, value: W1): Map[K, W1]    = underlying.updated(key, value)
  }

  /** The chain X1 -> ... -> Xn, whose tables count their lookups. */
  def chain(n: Int): (BayesNet[Boolean], RandomVariable[Boolean], RandomVariable[Boolean], Array[Int]) = {
    val counter   = Array(0)
    val variables = (1 to n).toList.map(i => RandomVariable.boolean(s"X$i"))
    def table(rows: Map[List[Boolean], Double]): Map[List[Boolean], Distribution[Boolean]] =
      new CountingMap(rows.map { case (row, p) => row -> Map(true -> p, false -> (1 - p)) }, counter)
    val nodes = BayesNode(variables.head, Nil, table(Map(List.empty[Boolean] -> 0.5))) ::
      variables.zip(variables.tail).map {
        case (parent, child) => BayesNode(child, List(parent), table(Map(List(true) -> 0.7, List(false) -> 0.2)))
      }
    (BayesNet(nodes), variables.head, variables.last, counter)
  }

  /** The politics network: BrokeElectionLaw, Indicted, PoliticallyMotivatedProsecutor, FoundGuilty, Jailed. */
  val politicsVariables: List[RandomVariable[Boolean]] = List("B", "I", "M", "G", "J").map(RandomVariable.boolean)

  /** The network of the politics exercise (14.16 and 14.17). */
  val politicsNet: BayesNet[Boolean] = {
    val List(b, i, m, g, j) = politicsVariables
    BayesNet(
      List(
        BayesNode.boolean(b, Nil, Map(List.empty[Boolean] -> 0.9)),
        BayesNode.boolean(m, Nil, Map(List.empty[Boolean] -> 0.1)),
        BayesNode.boolean(
          i,
          List(b, m),
          Map(List(true, true) -> 0.9, List(true, false) -> 0.5, List(false, true) -> 0.5, List(false, false) -> 0.1)
        ),
        BayesNode.boolean(
          g,
          List(b, i, m),
          (for { x <- List(true, false); y <- List(true, false); z <- List(true, false) } yield List(x, y, z) -> {
            if (!y) 0.0 else if (x) { if (z) 0.9 else 0.8 } else { if (z) 0.2 else 0.1 }
          }).toMap
        ),
        BayesNode.boolean(j, List(g), Map(List(true) -> 0.9, List(false) -> 0.0))
      )
    )
  }

  def politics(): Boolean = {
    val List(b, i, m, g, j) = politicsVariables
    val bn                  = politicsNet
    val entry: Event[Boolean] = Map(b -> true, i -> true, m -> false, g -> true, j -> true)
    val product               = bn.nodes.map(node => node.p(entry(node.variable), entry)).product
    val e: Event[Boolean]     = Map(b -> true, i -> true, m -> true)
    val enumerated            = EnumerationAsk(j, e, bn)(true)
    math.abs(product - 0.9 * 0.9 * 0.5 * 0.8 * 0.9) < 1e-12 &&
    math.abs(enumerated - EliminationAsk(j, e, bn)(true)) < 1e-12 &&
    math.abs(enumerated - 0.81) < 1e-12
  }
}

/** Helpers of the exercises of chapter 14. */
object Exercises14Partial {

  /** All the rows of n Boolean values. */
  def rows(n: Int): List[List[Boolean]] =
    (1 to n).foldLeft(List(List.empty[Boolean]))((acc, _) => for { v <- List(true, false); r <- acc } yield v :: r)

  /** The table of P(true) of a Boolean node with n parents. */
  def cptOf(n: Int)(f: List[Boolean] => Double): Map[List[Boolean], Double] = rows(n).map(r => r -> f(r)).toMap

  def root(v: RandomVariable[Boolean], p: Double): BayesNode[Boolean] =
    BayesNode.boolean(v, Nil, Map(List.empty[Boolean] -> p))

  /** The entry of the full joint distribution of the network for a complete event. */
  def fullJoint(bn: BayesNet[Boolean], e: Event[Boolean]): Double = bn.nodes.map(n => n.p(e(n.variable), e)).product

  /** Vose's alias method: the probability of keeping each column and its alias. */
  def aliasTable(p: Vector[Double]): (Vector[Double], Vector[Int]) = {
    val k      = p.size
    val scaled = p.map(_ * k).toArray
    val prob   = Array.fill(k)(1.0)
    val alias  = Array.tabulate(k)(identity)
    val (small, large) = (mutable.Stack[Int](), mutable.Stack[Int]())
    scaled.indices.foreach(i => if (scaled(i) < 1) small.push(i) else large.push(i))
    while (small.nonEmpty && large.nonEmpty) {
      val (s, l) = (small.pop(), large.pop())
      prob(s) = scaled(s)
      alias(s) = l
      scaled(l) -= 1 - scaled(s)
      if (scaled(l) < 1) small.push(l) else large.push(l)
    }
    (prob.toVector, alias.toVector)
  }
}
