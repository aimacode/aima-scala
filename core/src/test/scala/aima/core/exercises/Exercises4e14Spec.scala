package aima.core.exercises

import aima.core.exercises.Exercises4e12Spec.{boolNet, ev, v}
import aima.core.probability._
import aima.core.probability.temporal._
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises new in the 4th edition, chapter 14 (Probabilistic Reasoning over Time), of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises4e14Spec extends Specification {
  import Exercises4e14Spec._

  // 4e/14/OBJT
  "ch4e14_ex1: the distribution of the chain A -> B -> C at time n, and its first passages" in {
    val (p, q) = (0.6, 0.3)
    val m      = Vector(Vector(p, 1 - p, 0.0), Vector(0.0, q, 1 - q), Vector(0.0, 0.0, 1.0))
    val chain  = HiddenMarkovModel[Unit](m, Map(() -> Vector(1.0, 1.0, 1.0)), Vector(1.0, 0.0, 0.0))
    // the distribution at time n, by forward steps with no evidence
    val beliefs = (1 to 7).scanLeft(Vector(1.0, 0.0, 0.0))((belief, _) => chain.forward(belief, ())).toList
    beliefs.forall(b => close(b.sum, 1.0)) must beTrue
    // they are the powers of the transition matrix
    beliefs.zipWithIndex.forall { case (b, n) => allClose(power(m, n)(0), b) } must beTrue
    // the first passages: make the target absorbing, and the probability of first reaching it at time n is the
    // increase of the probability of being there
    List(1, 2).forall { target =>
      val absorbing = m.updated(target, Vector.tabulate(3)(j => if (j == target) 1.0 else 0.0))
      val reached   = (0 until 30).map(n => power(absorbing, n)(0)(target))
      val first     = reached.zip(reached.tail).map { case (a, b) => b - a }
      first.forall(_ >= -1e-12) && close(first.sum, 1.0, 1e-6)
    } must beTrue
    // the state is A only at the start, so A is left at most once and never re-entered
    beliefs.zip(beliefs.tail).forall { case (b, c) => b(0) >= c(0) && b(2) <= c(2) } must beTrue
  }

  // 4e/14/STAD
  "ch4e14_ex2: the stationary distribution of the chain" in {
    val chain  = HiddenMarkovModel[Unit](Vector(Vector(0.25, 0.75, 0.0), Vector(0.75, 0.0, 0.25), Vector(0.0, 0.5, 0.5)),
      Map(() -> Vector(1.0, 1.0, 1.0)), Vector(1.0, 0.0, 0.0))
    val belief = (1 to 200).foldLeft(Vector(1.0, 0.0, 0.0))((b, _) => chain.forward(b, ()))
    // as in the authors' answer
    allClose(belief, Vector(0.4, 0.4, 0.2)) must beTrue
    allClose(Matrix.times(chain.transition.transpose, belief), belief) must beTrue
  }

  // 4e/14/LIKL
  "ch4e14_ex3: the unnormalized forward message gives the likelihood of the evidence" in {
    val hmm = HiddenMarkovModel[Boolean](Vector(Vector(0.7, 0.3), Vector(0.3, 0.7)),
      Map(true -> Vector(0.9, 0.2), false -> Vector(0.1, 0.8)), Vector(0.5, 0.5))
    val dbn = DynamicBayesNet[Boolean](
      List(SliceNode.boolean("R", Nil, Map(List.empty[Boolean] -> 0.5))),
      List(SliceNode.boolean("R", List(SliceParent("R", previous = true)), Map(List(true) -> 0.7, List(false) -> 0.3))),
      List(SliceNode.boolean("U", List(SliceParent("R")), Map(List(true) -> 0.9, List(false) -> 0.2)))
    )
    List(List(true), List(true, true), List(true, false, true), List(false, false, true, true)).forall { umbrellas =>
      // P(e_1:t) as the product of P(u_t | u_1:t-1), by enumeration on the unrolled net
      val net = dbn.unroll(umbrellas.size)
      val e   = evidenceOf(umbrellas.map(u => Map("U" -> u)))
      val likelihood = umbrellas.indices.map { i =>
        val prefix = e.filter { case (x, _) => x.name.split("_")(1).toInt <= i }
        EnumerationAsk(v(s"U_${i + 1}"), prefix, net)(umbrellas(i))
      }.product
      // and the normalized message is the filtering message of forward
      val message = umbrellas.foldLeft(hmm.prior)((l, u) => Matrix.pointwise(hmm.sensor(u), Matrix.times(hmm.transition.transpose, l)))
      val belief  = umbrellas.foldLeft(hmm.prior)((b, u) => hmm.forward(b, u))
      close(hmm.likelihood(umbrellas), likelihood) && allClose(message.map(_ / message.sum), belief)
    } must beTrue
  }

  // 4e/14/ELPS
  "ch4e14_ex5: filtering over the pairs (X, Z) agrees with enumeration on the two unrolled networks" in {
    val random       = new Random(5L)
    val observations = List(true, false, false, true)
    // (i) X_t depends on X_t-1 and Z_t-1, Z_t on nothing, E_t on X_t and Z_t
    val (px, pz, pe) = (booleanCpt(random, 2), random.between(0.1, 0.9), booleanCpt(random, 2))
    val first = DynamicBayesNet[Boolean](
      List(SliceNode.boolean("X", Nil, Map(List.empty[Boolean] -> 0.5)), SliceNode.boolean("Z", Nil, Map(List.empty[Boolean] -> pz))),
      List(SliceNode.boolean("X", List(SliceParent("X", previous = true), SliceParent("Z", previous = true)), px),
        SliceNode.boolean("Z", Nil, Map(List.empty[Boolean] -> pz))),
      List(SliceNode.boolean("E", List(SliceParent("X"), SliceParent("Z")), pe))
    )
    val transitionI: (Pair, Pair, Option[Boolean]) => Double = (a, b, _) => bern(px(List(a._1, a._2)), b._1) * bern(pz, b._2)
    // (ii) Z_t depends on E_t-1, X_t on X_t-1 and Z_t, E_t on X_t and Z_t
    val (qz, qx, qe) = (booleanCpt(random, 1), booleanCpt(random, 2), booleanCpt(random, 2))
    val qz0          = random.between(0.1, 0.9)
    val second = DynamicBayesNet[Boolean](
      List(SliceNode.boolean("Z", Nil, Map(List.empty[Boolean] -> qz0)), SliceNode.boolean("X", List(SliceParent("Z")), booleanCpt(random, 1)),
        SliceNode.boolean("E", List(SliceParent("X"), SliceParent("Z")), qe)),
      List(SliceNode.boolean("Z", List(SliceParent("E", previous = true)), qz),
        SliceNode.boolean("X", List(SliceParent("X", previous = true), SliceParent("Z")), qx)),
      List(SliceNode.boolean("E", List(SliceParent("X"), SliceParent("Z")), qe))
    )
    val transitionII: (Pair, Pair, Option[Boolean]) => Double = (a, b, previous) =>
      bern(qz(previous.toList), b._2) * bern(qx(List(a._1, b._2)), b._1)
    List[(DynamicBayesNet[Boolean], (Pair, Pair, Option[Boolean]) => Double, Map[List[Boolean], Double], Option[Boolean])](
      (first, transitionI, pe, None),
      (second, transitionII, qe, Some(true))
    ).forall {
      case (dbn, transition, sensorCpt, e0) =>
        val steps  = observations.size
        val net    = dbn.unroll(steps)
        val given0 = e0.fold(ev())(x => ev("E_0" -> x))
        val e      = evidenceOf(observations.map(o => Map("E" -> o))) ++ given0
        // the prior belief over the pair at slice 0, by enumeration
        val prior = xzValues.map {
          case (a, b) =>
            EnumerationAsk(v("X_0"), given0 + (v("Z_0") -> b), dbn.unroll(0))(a) * EnumerationAsk(v("Z_0"), given0, dbn.unroll(0))(b)
        }.toVector
        val belief = pairFilter(observations, prior, transition, (o, b) => bern(sensorCpt(List(b._1, b._2)), o), e0)
        // the filtered beliefs over the pair agree with enumeration on the unrolled net
        xzValues.zip(belief).forall {
          case ((a, b), p) =>
            close(p, EnumerationAsk(v(s"X_$steps"), e + (v(s"Z_$steps") -> b), net)(a) * EnumerationAsk(v(s"Z_$steps"), e, net)(b))
        } && close(belief.sum, 1.0)
    } must beTrue
  }

  // 4e/14/TRFC
  "ch4e14_ex6: the forward and Viterbi updates of the network with the sensor on two slices" in {
    val random       = new Random(6L)
    val (px, ps, pg) = (booleanCpt(random, 1), booleanCpt(random, 2), booleanCpt(random, 1))
    val dbn = DynamicBayesNet[Boolean](
      List(SliceNode.boolean("X", Nil, Map(List.empty[Boolean] -> 0.5))),
      List(SliceNode.boolean("X", List(SliceParent("X", previous = true)), px)),
      List(SliceNode.boolean("S", List(SliceParent("X", previous = true), SliceParent("X")), ps),
        SliceNode.boolean("G", List(SliceParent("X")), pg))
    )
    val observations = List(Map("S" -> true, "G" -> false), Map("S" -> false, "G" -> false), Map("S" -> true, "G" -> true))
    val tf           = List(true, false)
    // (a) the forward update of the authors' answer, normalized, agrees with enumeration
    observations.indices.foldLeft((Map(true -> 0.5, false -> 0.5), true)) {
      case ((belief, good), i) =>
        val obs = observations(i)
        val update = tf.map { x =>
          (x, tf.map(y => bern(ps(List(y, x)), obs("S")) * bern(pg(List(x)), obs("G")) * bern(px(List(y)), x) * belief(y)).sum)
        }.toMap
        val next  = update.map { case (x, u) => (x, u / update.values.sum) }
        val exact = EnumerationAsk(v(s"X_${i + 1}"), evidenceOf(observations.take(i + 1)), dbn.unroll(i + 1))
        (next, good && close(next(true), exact(true)))
    }._2 must beTrue
    // (b) the Viterbi update of the authors' answer gives the most likely sequence
    val (m, back) = observations.foldLeft((Map(true -> 0.5, false -> 0.5), List.empty[Map[Boolean, Boolean]])) {
      case ((score, trail), obs) =>
        val best = tf.map(x => (x, tf.maxBy(y => bern(ps(List(y, x)), obs("S")) * bern(px(List(y)), x) * score(y)))).toMap
        val next = tf.map { x =>
          (x, bern(ps(List(best(x), x)), obs("S")) * bern(pg(List(x)), obs("G")) * bern(px(List(best(x))), x) * score(best(x)))
        }.toMap
        (next, trail :+ best)
    }
    val path  = back.tail.reverse.foldLeft(List(tf.maxBy(m)))((path, best) => best(path.head) :: path)
    val steps = observations.size
    val net   = dbn.unroll(steps)
    val e     = evidenceOf(observations)
    def joint(xs: List[Boolean]): Double = {
      val world = e ++ xs.zipWithIndex.map { case (x, t) => (v(s"X_$t"), x) }
      net.nodes.map(n => n.p(world(n.variable), world)).product
    }
    val sequences = (0 to steps).foldLeft(List(List.empty[Boolean]))((xs, _) => for (x <- xs; b <- tf) yield x :+ b)
    path must_== sequences.maxBy(joint).tail
  }

  // 4e/14/PFDP
  "ch4e14_ex12: the policy and the state given the actions, exactly and by an adapted particle filter" in {
    val random       = new Random(12L)
    val (net, pa, ps) = policyNet(5, random)
    // (a) the three sets of the authors' answer make S_4 independent of S_2, S_3 alone not
    val actions = List("A_1", "A_2", "A_3")
    List("S_3" :: actions, List("Pi", "S_3"), List("Pi", "S_3") ++ actions).forall { z =>
      net.dSeparated(Set(v("S_4")), Set(v("S_2")), z.map(v).toSet)
    } must beTrue
    net.dSeparated(Set(v("S_4")), Set(v("S_2")), Set(v("S_3"))) must beFalse
    val a  = List(true, false, false, true, true)
    val tf = List(true, false)
    // P(Pi, S_t | a_1:t) by enumeration
    def exact(t: Int): Map[(Boolean, Boolean), Double] = {
      val e   = (1 to t).map(i => (v(s"A_$i"), a(i - 1))).toMap
      val sub = BayesNet(net.nodes.filter(n => slice(n.variable.name) <= t))
      (for {
        p <- tf
        s <- tf
      } yield ((p, s), EnumerationAsk(v("Pi"), e + (v(s"S_$t") -> s), sub)(p) * EnumerationAsk(v(s"S_$t"), e, sub)(s))).toMap
    }
    // (b) the recursion of the authors' answer
    val message = (2 to 5).foldLeft(exact(1)) { (previous, t) =>
      val update = (for {
        p <- tf
        s <- tf
      } yield ((p, s), tf.map(y => previous((p, y)) * bern(pa(List(p, s)), a(t - 1)) * bern(ps(List(y, a(t - 2))), s)).sum)).toMap
      val next   = update.map { case (k, u) => (k, u / update.values.sum) }
      val target = exact(t)
      require(next.forall { case (k, value) => close(value, target(k)) }, s"the recursion differs from enumeration at $t")
      next
    }
    // (c) the adapted particle filter of the authors' answer comes close to it
    val sampler = new Random(120L)
    val n       = 20000
    val priorPi = net.node(v("Pi")).cpt(Nil)(true)
    val priorS  = net.node(v("S_1")).cpt(Nil)(true)
    def resample(particles: Vector[(Boolean, Boolean)], action: Boolean): Vector[(Boolean, Boolean)] =
      ParticleFiltering.weightedSampleWithReplacement(n, particles, particles.map { case (p, s) => bern(pa(List(p, s)), action) }, sampler)
    val start = resample(Vector.fill(n)((sampler.nextDouble() < priorPi, sampler.nextDouble() < priorS)), a.head)
    val particles = (2 to 5).foldLeft(start) { (particles, t) =>
      resample(particles.map { case (p, s) => (p, sampler.nextDouble() < ps(List(s, a(t - 2)))) }, a(t - 1))
    }
    val estimate = particles.count(_._1).toDouble / n
    math.abs(estimate - (message((true, true)) + message((true, false)))) must beLessThan(0.02)
  }

  // 4e/14/BATT
  "ch4e14_ex13: a Kalman filter tracks the battery level better than the meter alone" in {
    // a linear-Gaussian version of the battery: the state is (Battery, 1), the battery drains at the rate r, and the
    // meter reads it with standard deviation 0.1
    val (r, drift, noise) = (0.01, 0.005, 0.1)
    val kf = KalmanFilter(Vector(Vector(1.0, -r), Vector(0.0, 1.0)), Vector(Vector(1.0, 0.0)),
      Vector(Vector(drift * drift, 0.0), Vector(0.0, 0.0)), Vector(Vector(noise * noise)))
    val random = new Random(13L)
    val levels = (1 to 60).scanLeft(1.0)((level, _) => math.max(level - r + drift * random.nextGaussian(), 0.0)).tail.toList
    val readings  = levels.map(_ + noise * random.nextGaussian())
    val estimates = kf.run(Vector(0.9, 1.0), Vector(Vector(0.05, 0.0), Vector(0.0, 0.0)), readings.map(Vector(_)))
    val filtered  = estimates.map(_._1(0))
    def meanError(xs: List[Double]): Double = xs.zip(levels).drop(10).map { case (x, y) => math.abs(x - y) }.sum / 50
    // the filter tracks the level better than the meter alone, and its variance shrinks
    meanError(filtered) must beLessThan(meanError(readings) / 2)
    estimates.last._2(0)(0) must beLessThan(estimates.head._2(0)(0))
  }

  // 4e/14/DRGT
  "ch4e14_ex16: the two prediction steps of the drought network agree with enumeration" in {
    // the CPTs read from the state diagrams, P(+r_t | d_t, r_t-1)
    val dbn = DynamicBayesNet[Boolean](
      List(SliceNode.boolean("D", Nil, Map(List.empty[Boolean] -> 0.5)), SliceNode.boolean("R", Nil, Map(List.empty[Boolean] -> 0.5))),
      List(SliceNode.boolean("D", List(SliceParent("D", previous = true)), Map(List(true) -> 0.9, List(false) -> 0.1)),
        SliceNode.boolean("R", List(SliceParent("D"), SliceParent("R", previous = true)),
          Map(List(true, true) -> 0.2, List(true, false) -> 0.1, List(false, true) -> 0.4, List(false, false) -> 0.2))),
      Nil
    )
    val rains = List(true, false, false, true)
    val t     = rains.size
    val e     = rains.zipWithIndex.map { case (x, i) => (v(s"R_${i + 1}"), x) }.toMap
    val tf    = List(true, false)
    // from the filtered drought
    val pd    = EnumerationAsk(v(s"D_$t"), e, dbn.unroll(t))
    val net   = dbn.unroll(t + 1)
    val pNext = tf.map(d => (d, tf.map(y => EnumerationAsk(v(s"D_${t + 1}"), ev(s"D_$t" -> y), net)(d) * pd(y)).sum)).toMap
    close(pNext(true), EnumerationAsk(v(s"D_${t + 1}"), e, net)(true)) must beTrue
    val rNext = tf.map(d => pNext(d) * EnumerationAsk(v(s"R_${t + 1}"), ev(s"D_${t + 1}" -> d, s"R_$t" -> rains.last), net)(true)).sum
    close(rNext, EnumerationAsk(v(s"R_${t + 1}"), e, net)(true)) must beTrue
    close(rNext, EliminationAsk(v(s"R_${t + 1}"), e, net)(true)) must beTrue
  }
}

object Exercises4e14Spec {

  type Pair = (Boolean, Boolean)

  val xzValues: List[Pair] = List((true, true), (true, false), (false, true), (false, false))

  def close(x: Double, y: Double, tolerance: Double = 1e-9): Boolean = math.abs(x - y) <= tolerance

  def allClose(xs: Vector[Double], ys: Vector[Double]): Boolean =
    xs.size == ys.size && xs.zip(ys).forall { case (x, y) => math.abs(x - y) <= 1e-8 + 1e-5 * math.abs(y) }

  def bern(p: Double, value: Boolean): Double = if (value) p else 1 - p

  def power(m: Vector[Vector[Double]], n: Int): Vector[Vector[Double]] =
    (1 to n).foldLeft(Matrix.identity(m.size))((acc, _) => Matrix.multiply(acc, m))

  /** A random table of P(true) for each row of values of the parents. */
  def booleanCpt(random: Random, parents: Int): Map[List[Boolean], Double] =
    Factor.assignments(List.fill(parents)(RandomVariable.boolean("parent"))).map(row => (row, random.between(0.1, 0.9))).toMap

  /** The evidence of the slices 1, 2, ..., by the names of the variables. */
  def evidenceOf(observations: List[Map[String, Boolean]]): Event[Boolean] =
    observations.zipWithIndex.flatMap {
      case (obs, i) => obs.map { case (name, value) => (v(s"${name}_${i + 1}"), value) }
    }.toMap

  /** Filtering over the xzValues (X, Z), each step a forward step of a hidden Markov model whose transition (built from
    * the CPTs, and given the previous evidence) and sensor are the arguments.
    */
  def pairFilter(
      observations: List[Boolean],
      prior: Vector[Double],
      transition: (Pair, Pair, Option[Boolean]) => Double,
      sensor: (Boolean, Pair) => Double,
      previous: Option[Boolean]
  ): Vector[Double] =
    observations
      .foldLeft((prior, previous)) {
        case ((belief, before), e) =>
          val hmm = HiddenMarkovModel[Boolean](xzValues.map(a => xzValues.map(b => transition(a, b, before)).toVector).toVector,
            Map(e -> xzValues.map(b => sensor(e, b)).toVector), belief)
          (hmm.forward(belief, e), Some(e))
      }
      ._1

  def slice(name: String): Int = if (name.contains("_")) name.split("_")(1).toInt else 0

  /** The net of the figure over the slices 1, ..., steps, with two policies and two states. */
  def policyNet(steps: Int, random: Random): (BayesNet[Boolean], Map[List[Boolean], Double], Map[List[Boolean], Double]) = {
    val start = List(("Pi", List.empty[String], Map(List.empty[Boolean] -> random.between(0.2, 0.8))),
      ("S_1", List.empty[String], Map(List.empty[Boolean] -> random.between(0.2, 0.8))))
    val pa = booleanCpt(random, 2)
    val ps = booleanCpt(random, 2)
    val slices = (1 to steps).toList.flatMap { t =>
      (if (t > 1) List((s"S_$t", List(s"S_${t - 1}", s"A_${t - 1}"), ps)) else Nil) :+ ((s"A_$t", List("Pi", s"S_$t"), pa))
    }
    (boolNet(start ++ slices), pa, ps)
  }
}
