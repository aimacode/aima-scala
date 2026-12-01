package aima.core.exercises

import aima.core.probability.BayesNetExamples._
import aima.core.probability._
import org.specs2.mutable.Specification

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

  def coinPosterior(): (Distribution[String], Distribution[String]) = {
    val coin  = RandomVariable("Coin", List("a", "b", "c"))
    val flips = (1 to 3).toList.map(i => RandomVariable(s"X$i", List("H", "T")))
    val heads = Map("a" -> 0.2, "b" -> 0.6, "c" -> 0.8)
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
  }

  // 14-Probabilistic-Reasoning/ex_2
  "ch14_ex2: enumeration and elimination agree that coin b is the most likely after two heads and a tail" in {
    val (enumerated, eliminated) = coinPosterior()
    close(enumerated, eliminated) must beTrue
    enumerated.maxBy(_._2)._1 must beEqualTo(mostLikelyCoin())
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
  }

  // 14-Probabilistic-Reasoning/ex_16
  "ch14_ex16: the joint entry of the politics network is the product of its CPT entries, and P(J | b, i, m) agrees" in {
    politics() must beTrue
  }

  // 14-Probabilistic-Reasoning/ex_17
  "ch14_ex17: the joint entry of the politics network is the product of its CPT entries, and P(J | b, i, m) agrees" in {
    politics() must beTrue
  }

  // 14-Probabilistic-Reasoning/ex_18
  "ch14_ex18: elimination equals enumeration, and on chains it reads the CPTs linearly many times" in {
    val e: Event[Boolean] = Map(johnCalls -> true, maryCalls -> true)
    close(EliminationAsk(burglary, e, burglaryNetwork), EnumerationAsk(burglary, e, burglaryNetwork)) must beTrue
    EnumerationAsk(burglary, e, burglaryNetwork)(true) must beCloseTo(0.284, 1e-3)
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
  def politics(): Boolean = {
    val List(b, i, m, g, j) = List("B", "I", "M", "G", "J").map(RandomVariable.boolean)
    val bn = BayesNet(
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
    val entry: Event[Boolean] = Map(b -> true, i -> true, m -> false, g -> true, j -> true)
    val product               = bn.nodes.map(node => node.p(entry(node.variable), entry)).product
    val e: Event[Boolean]     = Map(b -> true, i -> true, m -> true)
    val enumerated            = EnumerationAsk(j, e, bn)(true)
    math.abs(product - 0.9 * 0.9 * 0.5 * 0.8 * 0.9) < 1e-12 &&
    math.abs(enumerated - EliminationAsk(j, e, bn)(true)) < 1e-12 &&
    math.abs(enumerated - 0.81) < 1e-12
  }
}
