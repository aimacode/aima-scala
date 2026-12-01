package aima.core.exercises

import aima.core.probability.DentistDomain.{catchVariable, cavity, joint, toothache}
import aima.core.probability._
import org.specs2.mutable.Specification

/**
 * Tests of the exercises of chapter 13 (Quantifying Uncertainty) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises13Spec extends Specification {
  import Exercises13Spec._

  /** The sum of the entries of the dentist table whose row (toothache, catch, cavity) satisfies the condition. */
  def tableSum(condition: List[Boolean] => Boolean): Double =
    joint.table.collect { case (row, p) if condition(row) => p }.sum

  def dentistQueries(): Boolean = {
    val pToothache = joint.p(Map(toothache -> true))
    val pCavity    = joint.ask(cavity, noEvidence)
    val pCatch     = joint.ask(catchVariable, noEvidence)
    val toothacheGivenCavity = joint.ask(toothache, Map(cavity -> true))
    val cavityGivenCatch     = joint.ask(cavity, Map(catchVariable -> true))
    // toothache | catch, by inclusion-exclusion over the conjunctive events of the library
    def either(c: Boolean): Double =
      joint.p(Map(cavity -> c, toothache -> true)) + joint.p(Map(cavity -> c, catchVariable -> true)) -
        joint.p(Map(cavity -> c, toothache -> true, catchVariable -> true))
    val cavityGivenEither = Distribution.normalize(Map(true -> either(true), false -> either(false)))
    val direct = {
      val t = tableSum(r => (r(0) || r(1)) && r(2))
      val f = tableSum(r => (r(0) || r(1)) && !r(2))
      t / (t + f)
    }
    List(
      math.abs(pToothache - tableSum(_.head)) < 1e-12,
      math.abs(pCavity(true) - tableSum(_(2))) < 1e-12,
      math.abs(pCatch(true) - tableSum(_(1))) < 1e-12,
      math.abs(toothacheGivenCavity(true) - tableSum(r => r(0) && r(2)) / tableSum(_(2))) < 1e-12,
      math.abs(cavityGivenCatch(true) - tableSum(r => r(1) && r(2)) / tableSum(_(1))) < 1e-12,
      math.abs(cavityGivenEither(true) - direct) < 1e-12,
      math.abs(pToothache - 0.2) < 1e-12,
      math.abs(direct - 0.4615384615) < 1e-9
    ).forall(identity)
  }

  // 13-Quantifying-Uncertainity/ex_8
  "ch13_ex8: the queries on the dentist table are the normalized sums of its entries" in {
    dentistQueries() must beTrue
  }

  // 13-Quantifying-Uncertainity/ex_9
  "ch13_ex9: the queries on the dentist table are the normalized sums of its entries" in {
    dentistQueries() must beTrue
  }

  // 13-Quantifying-Uncertainity/ex_16
  "ch13_ex16: a positive test B is more indicative of the virus than a positive test A" in {
    def posterior(sensitivity: Double, falsePositive: Double): (Double, Double) = {
      val bn       = test(0.01, sensitivity, falsePositive)
      val enumerated = EnumerationAsk(disease, Map(positive -> true), bn)(true)
      (enumerated, bayes(0.01, sensitivity, falsePositive))
    }
    val (a, bayesA) = posterior(0.95, 0.10)
    val (b, bayesB) = posterior(0.90, 0.05)
    a must beCloseTo(bayesA, 1e-12)
    b must beCloseTo(bayesB, 1e-12)
    b must beGreaterThan(a)
  }

  // 13-Quantifying-Uncertainity/ex_18
  "ch13_ex18: with a prior of 1/10000 a positive 99% accurate test means the disease with probability below 1%" in {
    val p = EnumerationAsk(disease, Map(positive -> true), test(1e-4, 0.99, 0.01))(true)
    p must beCloseTo(bayes(1e-4, 0.99, 0.01), 1e-12)
    p must beCloseTo(0.0098, 1e-4)
  }

  // 13-Quantifying-Uncertainity/ex_19
  "ch13_ex19: with a prior of 1/100000 a positive 99% accurate test means the disease with probability 0.1%" in {
    val p = EnumerationAsk(disease, Map(positive -> true), test(1e-5, 0.99, 0.01))(true)
    p must beCloseTo(bayes(1e-5, 0.99, 0.01), 1e-12)
    p must beCloseTo(0.00099, 1e-5)
  }

  // 13-Quantifying-Uncertainity/ex_22
  "ch13_ex22: the probability of the fake coin after k heads follows Bayes' rule" in {
    (for {
      n <- List(2, 5, 10)
      k <- List(1, 2, 5)
    } yield {
      val fake  = RandomVariable.boolean("Fake")
      val flips = (1 to k).toList.map(i => RandomVariable.boolean(s"Head$i"))
      val bn = BayesNet(
        BayesNode.boolean(fake, Nil, Map(List.empty[Boolean] -> 1.0 / n)) ::
          flips.map(h => BayesNode.boolean(h, List(fake), Map(List(true) -> 1.0, List(false) -> 0.5)))
      )
      val expected = (1.0 / n) / (1.0 / n + (n - 1.0) / n * math.pow(0.5, k.toDouble))
      val heads: Event[Boolean] = flips.map(_ -> true).toMap
      math.abs(EnumerationAsk(fake, heads, bn)(true) - expected) < 1e-12
    }).forall(b => b) must beTrue
  }

  // 13-Quantifying-Uncertainity/ex_23
  "ch13_ex23: normalizing the two meningitis values gives probabilities in the same ratio" in {
    val (m, notM) = (0.7 * 1.0 / 50000, 0.01 * (1 - 1.0 / 50000))
    val d         = Distribution.normalize(Map(true -> m, false -> notM))
    (d(true) + d(false)) must beCloseTo(1.0, 1e-12)
    (d(true) / d(false)) must beCloseTo(m / notM, 1e-9)
  }

  // 13-Quantifying-Uncertainity/ex_26
  "ch13_ex26: the witness of a blue taxi is right with probability 0.25 if 90% of the taxis are green" in {
    val blue = RandomVariable.boolean("Blue")
    val says = RandomVariable.boolean("LooksBlue")
    def taxi(prior: Double): BayesNet[Boolean] =
      BayesNet(
        List(
          BayesNode.boolean(blue, Nil, Map(List.empty[Boolean] -> prior)),
          BayesNode.boolean(says, List(blue), Map(List(true) -> 0.75, List(false) -> 0.25))
        )
      )
    val skewed = EnumerationAsk(blue, Map(says -> true), taxi(0.1))(true)
    skewed must beCloseTo(0.1 * 0.75 / (0.1 * 0.75 + 0.9 * 0.25), 1e-12)
    skewed must beCloseTo(0.25, 1e-12)
    EnumerationAsk(blue, Map(says -> true), taxi(0.5))(true) must beCloseTo(0.75, 1e-12)
  }

  // 13-Quantifying-Uncertainity/ex_27
  "ch13_ex27: on a naive Bayes network the posterior of the cause is the normalized product of the observed effects" in {
    val cause   = RandomVariable.boolean("Cause")
    val effects = (1 to 4).toList.map(i => RandomVariable.boolean(s"Effect$i"))
    val given   = Map(true -> List(0.9, 0.7, 0.4, 0.2), false -> List(0.3, 0.5, 0.6, 0.1))
    val bn = BayesNet(
      BayesNode.boolean(cause, Nil, Map(List.empty[Boolean] -> 0.3)) ::
        effects.zipWithIndex.map {
          case (e, i) => BayesNode.boolean(e, List(cause), Map(List(true) -> given(true)(i), List(false) -> given(false)(i)))
        }
    )
    // Effect1 and Effect3 observed, the others not
    val evidence: Event[Boolean] = Map(effects(0) -> true, effects(2) -> false)
    def weight(c: Boolean): Double =
      (if (c) 0.3 else 0.7) * given(c)(0) * (1 - given(c)(2))
    EnumerationAsk(cause, evidence, bn)(true) must beCloseTo(weight(true) / (weight(true) + weight(false)), 1e-12)
  }

  // 13-Quantifying-Uncertainity/ex_30
  "ch13_ex30: with a pit prior of 0.01 the frontier probabilities are the normalized sums of the consistent models" in {
    val (p13, p22, p31) = (RandomVariable.boolean("P13"), RandomVariable.boolean("P22"), RandomVariable.boolean("P31"))
    val (b12, b21)      = (RandomVariable.boolean("B12"), RandomVariable.boolean("B21"))
    val prior           = Map(List.empty[Boolean] -> 0.01)
    val either          = Map(List(true, true) -> 1.0, List(true, false) -> 1.0, List(false, true) -> 1.0, List(false, false) -> 0.0)
    val bn = BayesNet(
      List(
        BayesNode.boolean(p13, Nil, prior),
        BayesNode.boolean(p22, Nil, prior),
        BayesNode.boolean(p31, Nil, prior),
        BayesNode.boolean(b12, List(p13, p22), either),
        BayesNode.boolean(b21, List(p22, p31), either)
      )
    )
    val breezes: Event[Boolean] = Map(b12 -> true, b21 -> true)
    val models = for {
      a <- List(true, false)
      b <- List(true, false)
      c <- List(true, false)
      if (a || b) && (b || c)
    } yield (List(a, b, c), List(a, b, c).map(x => if (x) 0.01 else 0.99).product)
    val total = models.map(_._2).sum
    def marginal(i: Int): Double = models.collect { case (m, p) if m(i) => p }.sum / total
    EnumerationAsk(p13, breezes, bn)(true) must beCloseTo(marginal(0), 1e-12)
    EnumerationAsk(p22, breezes, bn)(true) must beCloseTo(marginal(1), 1e-12)
    EnumerationAsk(p22, breezes, bn)(true) must beGreaterThan(0.98)
  }
}

object Exercises13Spec {
  val noEvidence: Event[Boolean] = Map.empty
  val disease: RandomVariable[Boolean]  = RandomVariable.boolean("Disease")
  val positive: RandomVariable[Boolean] = RandomVariable.boolean("Positive")

  /** A disease with the given prior and a test with the given sensitivity and false positive rate. */
  def test(prior: Double, sensitivity: Double, falsePositive: Double): BayesNet[Boolean] =
    BayesNet(
      List(
        BayesNode.boolean(disease, Nil, Map(List.empty[Boolean] -> prior)),
        BayesNode.boolean(positive, List(disease), Map(List(true) -> sensitivity, List(false) -> falsePositive))
      )
    )

  def bayes(prior: Double, sensitivity: Double, falsePositive: Double): Double =
    prior * sensitivity / (prior * sensitivity + (1 - prior) * falsePositive)
}
