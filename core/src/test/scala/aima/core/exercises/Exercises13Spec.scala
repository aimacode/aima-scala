package aima.core.exercises

import aima.core.probability.DentistDomain.{catchVariable, cavity, joint, toothache}
import aima.core.environment.wumpus.{ProbabilisticWumpusAgent, Room, WumpusCave}
import aima.core.learning.{DataSet, NaiveBayes}
import aima.core.probability._
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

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

  // 13-Quantifying-Uncertainity/ex_3
  "ch13_ex3: P(a | b, c) P(b | c) = P(b | a, c) P(a | c) on random joints, and the other two claims fail" in {
    val List(va, vb, vc) = List("A", "B", "C").map(RandomVariable.boolean)
    val rows             = for { x <- List(true, false); y <- List(true, false); z <- List(true, false) } yield List(x, y, z)
    def joint(weight: List[Boolean] => Double): JointDistribution[Boolean] = {
      val total = rows.map(weight).sum
      JointDistribution(List(va, vb, vc), rows.map(r => r -> weight(r) / total).toMap)
    }
    def cond(p: JointDistribution[Boolean], x: RandomVariable[Boolean], e: Event[Boolean]): Double =
      p.p(e.updated(x, true)) / p.p(e)
    val random = new Random(133L)
    List.fill(20) {
      val weights = rows.map(r => r -> (random.nextDouble() + 0.01)).toMap
      val p       = joint(weights)
      val left    = cond(p, va, Map(vb -> true, vc -> true)) * cond(p, vb, Map(vc -> true))
      val right   = cond(p, vb, Map(va -> true, vc -> true)) * cond(p, va, Map(vc -> true))
      math.abs(left - right) < 1e-12
    }.forall(b => b) must beTrue
    // A independent of B and C, but B = C
    val p2 = joint(r => if (r(1) == r(2)) 1.0 else 0.0)
    cond(p2, va, Map(vb -> true, vc -> true)) must beCloseTo(cond(p2, va, Map.empty[RandomVariable[Boolean], Boolean]), 1e-12)
    cond(p2, vb, Map(vc -> true)) must not(beCloseTo(cond(p2, vb, Map.empty[RandomVariable[Boolean], Boolean]), 1e-6))
    // A and B independent fair coins, and C = A xor B
    val p3 = joint(r => if (r(2) == (r(0) != r(1))) 1.0 else 0.0)
    cond(p3, va, Map(vb -> true)) must beCloseTo(cond(p3, va, Map.empty[RandomVariable[Boolean], Boolean]), 1e-12)
    cond(p3, va, Map(vb -> true, vc -> true)) must not(beCloseTo(cond(p3, va, Map(vc -> true)), 1e-6))
  }

  // 13-Quantifying-Uncertainity/ex_28
  "ch13_ex28: naive Bayes categorizes the documents of a toy bag of words" in {
    val words = List("ball", "goal", "team", "vote", "law", "party")
    val docs = List(
      (List(1, 1, 0, 0, 0, 0), "sport"), (List(1, 0, 1, 0, 0, 0), "sport"), (List(0, 1, 1, 0, 0, 1), "sport"),
      (List(1, 1, 1, 0, 0, 0), "sport"), (List(0, 0, 0, 1, 1, 0), "politics"), (List(0, 0, 0, 1, 0, 1), "politics"),
      (List(1, 0, 0, 0, 1, 1), "politics"), (List(0, 0, 0, 1, 1, 1), "politics")
    )
    def example(bits: List[Int]): Map[String, String] = words.zip(bits.map(_.toString)).toMap
    val h = NaiveBayes.discrete(DataSet(docs.map { case (bits, topic) => example(bits) + ("topic" -> topic) }, words, "topic"))
    List(List(1, 1, 0, 0, 0, 0), List(0, 0, 1, 0, 0, 0), List(0, 0, 0, 1, 1, 0), List(0, 0, 0, 0, 0, 1))
      .map(bits => h(example(bits))) must beEqualTo(List("sport", "sport", "politics", "politics"))
  }

  // 13-Quantifying-Uncertainity/ex_29
  "ch13_ex29: with exactly 3 pits among the unknown squares the pits are no longer independent" in {
    val squares = (for { x <- 1 to 4; y <- 1 to 4 if !Set((1, 1), (1, 2), (2, 1)).contains((x, y)) } yield s"P$x$y").toList
    val pits    = squares.map(RandomVariable.boolean)
    val (b12, b21) = (RandomVariable.boolean("B12"), RandomVariable.boolean("B21"))
    def has(row: List[Boolean], name: String): Boolean = row(squares.indexOf(name))
    // only the rows with three pits have weight, all the same
    val n = squares.size
    val rows = (0 until n).toList.combinations(3).map { chosen =>
      val row = (0 until n).toList.map(chosen.contains)
      (row ++ List(has(row, "P13") || has(row, "P22"), has(row, "P22") || has(row, "P31"))) -> 1.0
    }.toMap
    val joint = JointDistribution(pits ++ List(b12, b21), rows)
    def variable(name: String): RandomVariable[Boolean] = pits(squares.indexOf(name))
    def cond(x: String, e: Event[Boolean]): Double = joint.p(e.updated(variable(x), true)) / joint.p(e)
    val breezes: Event[Boolean] = Map(b12 -> true, b21 -> true)
    // the same by counting the models consistent with the breezes
    val consistent = rows.keys.filter(r => r(n) && r(n + 1)).toList
    def counted(name: String): Double = consistent.count(has(_, name)).toDouble / consistent.size
    cond("P13", breezes) must beCloseTo(counted("P13"), 1e-12)
    cond("P22", breezes) must beCloseTo(counted("P22"), 1e-12)
    cond("P31", breezes) must beCloseTo(cond("P13", breezes), 1e-12)
    val none: Event[Boolean] = Map.empty
    math.abs(cond("P13", Map(variable("P22") -> true)) * cond("P22", none) - cond("P13", none) * cond("P22", none)) must
      beGreaterThan(1e-3)
    // and the answers differ from those of independent pits with prior 0.2, 0.31 and 0.86
    def independent(name: String): Double = {
      val models = for { p13 <- List(true, false); p22 <- List(true, false); p31 <- List(true, false) if (p13 || p22) && (p22 || p31) } yield
        (Map("P13" -> p13, "P22" -> p22, "P31" -> p31), List(p13, p22, p31).map(b => if (b) 0.2 else 0.8).product)
      models.collect { case (m, w) if m(name) => w }.sum / models.map(_._2).sum
    }
    independent("P13") must beCloseTo(0.31, 0.005)
    independent("P22") must beCloseTo(0.86, 0.005)
    math.abs(cond("P13", breezes) - independent("P13")) must beGreaterThan(1e-3)
    math.abs(cond("P22", breezes) - independent("P22")) must beGreaterThan(1e-3)
  }

  // 13-Quantifying-Uncertainity/ex_31
  "ch13_ex31: with no safe square left, the wumpus agent risks the square least likely to hold a pit or the wumpus" in {
    import Exercises07Wumpus.{grid, runProgram}
    val program = ProbabilisticWumpusAgent.program(grid)
    val risks = (0 until 30).toList.flatMap { seed =>
      val trace = runProgram(program, WumpusCave.random(grid, new Random(seed.toLong)), 200)
      trace.zip(trace.tail).collect {
        case ((_, before), (_, state)) if state.risks.size > before.risks.size =>
          // no unvisited square was provably safe, and the target is the least dangerous by enumeration
          val (target, candidates) = state.risks.last
          val noSafe               = grid.rooms.filterNot(state.visited).forall(r => !program.safe(state.belief, r))
          val danger               = Exercises13Wumpus.dangerByEnumeration(state.observations, candidates)
          noSafe && math.abs(danger(target) - danger.values.min) < 1e-12
      }
    }
    risks.forall(identity) must beTrue
    risks.size must beGreaterThan(10)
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

/** The danger of the squares of the wumpus world of exercise 13.31, from the full joint distribution. */
object Exercises13Wumpus {

  private def neighbours(r: Room): List[Room] =
    List(Room(r.x - 1, r.y), Room(r.x + 1, r.y), Room(r.x, r.y - 1), Room(r.x, r.y + 1))
      .filter(n => n.x >= 1 && n.x <= 4 && n.y >= 1 && n.y <= 4)

  /** P(pit or wumpus) of each candidate square, from the joint distribution of the pits of the frontier (section
    * 13.6) and by counting the squares of the wumpus.
    */
  def dangerByEnumeration(observations: Map[Room, (Boolean, Boolean)], candidates: List[Room]): Map[Room, Double] = {
    val frontier = observations.keys.toList.flatMap(neighbours).distinct.filterNot(observations.contains)
    val worlds = frontier.foldRight(List(Set.empty[Room]))((r, rest) => rest ++ rest.map(_ + r)).map { holes =>
      val agrees = observations.forall { case (s, (b, _)) => b == neighbours(s).exists(holes) }
      (holes, if (agrees) frontier.map(r => if (holes(r)) 0.2 else 0.8).product else 0.0)
    }
    val total = worlds.map(_._2).sum
    val wumpus = (for {
      x <- 1 to 4
      y <- 1 to 4
    } yield Room(x, y)).filter { w =>
      w != Room(1, 1) && !observations.contains(w) && observations.forall { case (s, (_, st)) => st == neighbours(s).contains(w) }
    }
    candidates.map { r =>
      val pPit = if (frontier.contains(r)) worlds.collect { case (holes, p) if holes(r) => p }.sum / total else 0.2
      r -> (1 - (1 - pPit) * (1 - (if (wumpus.contains(r)) 1.0 / wumpus.size else 0.0)))
    }.toMap
  }
}
