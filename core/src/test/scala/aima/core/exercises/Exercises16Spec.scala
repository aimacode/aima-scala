package aima.core.exercises

import aima.core.probability.decision.{Decide, DecisionNetwork, InformationGatheringAgent, Request}
import aima.core.probability.{BayesNet, BayesNode, EnumerationAsk, Event, RandomVariable}
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises of chapter 16 (Making Simple Decisions) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises16Spec extends Specification {

  val (flavor, shape, wrapper) =
    (RandomVariable.boolean("Strawberry"), RandomVariable.boolean("Round"), RandomVariable.boolean("RedWrapper"))

  /** The candy network: P(strawberry), then P(round) and P(red wrapper) for strawberry and for anchovy candies. */
  def candyNet(straw: Double, roundStraw: Double, redStraw: Double, roundAnchovy: Double, redAnchovy: Double): BayesNet[Boolean] =
    BayesNet(
      List(
        BayesNode.boolean(flavor, Nil, Map(List.empty[Boolean] -> straw)),
        BayesNode.boolean(shape, List(flavor), Map(List(true) -> roundStraw, List(false) -> roundAnchovy)),
        BayesNode.boolean(wrapper, List(flavor), Map(List(true) -> redStraw, List(false) -> redAnchovy))
      )
    )

  def candy(straw: Double, roundStraw: Double, redStraw: Double, roundAnchovy: Double, redAnchovy: Double): Boolean = {
    val bn         = candyNet(straw, roundStraw, redStraw, roundAnchovy, redAnchovy)
    val red        = straw * redStraw + (1 - straw) * redAnchovy
    val (s, a)     = (straw * roundStraw * redStraw, (1 - straw) * roundAnchovy * redAnchovy)
    math.abs(EnumerationAsk(wrapper, Map.empty[RandomVariable[Boolean], Boolean], bn)(true) - red) < 1e-12 &&
    math.abs(EnumerationAsk(flavor, Map(shape -> true, wrapper -> true), bn)(true) - s / (s + a)) < 1e-12
  }

  // 16-Making-Simple-Decisions/ex_6
  "ch16_ex6: P(red wrapper) and P(strawberry | round, red) on the candy network are the sums and ratios of its CPTs" in {
    candy(0.75, 0.7, 0.7, 0.1, 0.1) must beTrue
    // as in the community answer
    val bn = candyNet(0.75, 0.7, 0.7, 0.1, 0.1)
    EnumerationAsk(wrapper, Map.empty[RandomVariable[Boolean], Boolean], bn)(true) must beCloseTo(0.55, 1e-12)
    EnumerationAsk(wrapper, Map(shape -> true), bn)(true) must beCloseTo(0.37 / 0.55, 1e-12)
    EnumerationAsk(flavor, Map(shape -> true, wrapper -> true), bn)(true) must beCloseTo(0.3675 / 0.37, 1e-12)
    math.round(0.3675 / 0.37 * 1000) must beEqualTo(993L)
    // the wrapped candies are worth, on average, what the unopened box is worth
    val List(strawRed, strawBrown) = List(true, false).map(r => EnumerationAsk(flavor, Map(wrapper -> r), bn)(true))
    strawRed must beCloseTo(0.525 / 0.55, 1e-12)
    strawBrown must beCloseTo(0.5, 1e-12)
    0.55 * strawRed + 0.45 * strawBrown must beCloseTo(0.75, 1e-12)
  }

  // 16-Making-Simple-Decisions/ex_7
  "ch16_ex7: P(red wrapper) and P(strawberry | round, red) on the candy network are the sums and ratios of its CPTs" in {
    candy(0.7, 0.8, 0.8, 0.1, 0.1) must beTrue
    // as in the community answer
    val bn = candyNet(0.7, 0.8, 0.8, 0.1, 0.1)
    EnumerationAsk(wrapper, Map.empty[RandomVariable[Boolean], Boolean], bn)(true) must beCloseTo(0.59, 1e-12)
    EnumerationAsk(flavor, Map(shape -> true, wrapper -> true), bn)(true) must beCloseTo(0.448 / 0.451, 1e-12)
  }

  /** The integral of f over [a, b] by Simpson's rule on n intervals. */
  def integral(f: Double => Double, a: Double, b: Double, n: Int = 20000): Double = {
    val h = (b - a) / n
    (f(a) + f(b) + (1 until n).map(i => (if (i % 2 == 1) 4 else 2) * f(a + i * h)).sum) * h / 3
  }

  /** The root of f in [a, b], where f changes sign, by bisection. */
  def root(f: Double => Double, a: Double, b: Double): Double =
    (1 to 200).foldLeft((a, b)) {
      case ((lo, hi), _) =>
        val mid = (lo + hi) / 2
        if ((f(lo) < 0) == (f(mid) < 0)) (mid, hi) else (lo, mid)
    } match { case (lo, hi) => (lo + hi) / 2 }

  /** The expected maximum of k independent standard normal variables. */
  def expectedMaxNormal(k: Int): Double = {
    def pdf(x: Double): Double = math.exp(-x * x / 2) / math.sqrt(2 * math.Pi)
    // the cumulative distribution by the series of Abramowitz and Stegun 26.2.17, with an error below 1e-7
    def cdf(x: Double): Double = {
      val t = 1 / (1 + 0.2316419 * math.abs(x))
      val tail = pdf(x) * t * (0.319381530 + t * (-0.356563782 + t * (1.781477937 + t * (-1.821255978 + t * 1.330274429))))
      if (x >= 0) 1 - tail else tail
    }
    integral(x => x * k * pdf(x) * math.pow(cdf(x), k - 1.0), -12, 12)
  }

  def round(x: Double, digits: Int): Double = math.round(x * math.pow(10, digits.toDouble)) / math.pow(10, digits.toDouble)

  // 16-Making-Simple-Decisions/ex_2
  "ch16_ex2: the expected maxima of 4 and 10 standard normal variables are 1.03 and 1.54" in {
    val (e4, e10) = (expectedMaxNormal(4), expectedMaxNormal(10))
    (round(e4, 2), round(e10, 2)) must beEqualTo((1.03, 1.54)) // as in the community answer
    round(e10 - e4, 2) must beEqualTo(0.51) // as in the community answer
  }

  // 16-Making-Simple-Decisions/ex_3
  "ch16_ex3: the expected maxima of 5 and 11 standard normal variables are 1.16 and 1.59" in {
    val (e5, e11) = (expectedMaxNormal(5), expectedMaxNormal(11))
    (round(e5, 2), round(e11, 2)) must beEqualTo((1.16, 1.59)) // as in the community answer
    round(e11 - e5, 2) must beEqualTo(0.42) // as in the community answer
  }

  // 16-Making-Simple-Decisions/ex_4
  "ch16_ex4: the St. Petersburg game is worth 2a + b, and a player with k dollars pays a logarithmic price" in {
    def log2(x: Double): Double = math.log(x) / math.log(2)
    val (a, b) = (3.0, 1.0)
    val eu     = (1 until 200).map(n => math.pow(2, -n.toDouble) * (a * n + b)).sum
    eu must beCloseTo(2 * a + b, 1e-9) // as in the community answer
    eu must beCloseTo(a * log2(4) + b, 1e-9) // as in the community answer
    def maxPrice(k: Double): Double = {
      def gain(c: Double): Double = (1 until 200).map(n => math.pow(2, -n.toDouble) * log2(k - c + math.pow(2, n.toDouble))).sum - log2(k)
      root(gain, 0, k + 1.999)
    }
    List(1.0 -> 2.82, 10.0 -> 4.97, 100.0 -> 7.79, 1000.0 -> 10.95, 10000.0 -> 14.24, 1e6 -> 20.87, 1e9 -> 30.84).forall {
      case (k, price) => round(maxPrice(k), 2) == price
    } must beTrue // as in the community answer
  }

  // 16-Making-Simple-Decisions/ex_1
  "ch16_ex1: at most 5 of 20 calibrated quartile intervals hit with probability 0.02" in {
    def choose(n: Int, k: Int): Long = (1 to k).foldLeft(1L)((acc, i) => acc * (n - k + i) / i)
    val p = (0 to 5).map(choose(20, _)).sum.toDouble / (1 << 20)
    round(p, 2) must beEqualTo(0.02) // as in the community answer
    round(math.sqrt(20 * 0.5 * 0.5), 1) must beEqualTo(2.2) // as in the community answer
  }

  // 16-Making-Simple-Decisions/ex_10
  "ch16_ex10: the lottery ticket has an expected monetary value of -0.3, and is worth buying if U(million) > 1.6e6" in {
    val emv = 10.0 / 50 + 1000000.0 / 2000000 - 1
    emv must beCloseTo(-0.3, 1e-12) // as in the community answer
    // EU(buy) = (1/50) 10 U1 + U_M / 2e6 > U1 iff U_M > 1.6e6 U1 (with U1 = U(S_k+1) = 1)
    def euBuy(uMillion: Double): Double = 10.0 / 50 + uMillion / 2000000
    euBuy(1600000) must beCloseTo(1.0, 1e-12) // as in the community answer
    (euBuy(1600001) > 1 && 1 > euBuy(1000000)) must beTrue
  }

  /** (U(sure), EU([p, prize; 1 - p, 0]), the certainty equivalent) for U(x) = -exp(-x / r). */
  def exponentialLottery(r: Double, sure: Double, p: Double, prize: Double): (Double, Double, Double) = {
    def u(x: Double): Double = -math.exp(-x / r)
    val eu                   = p * u(prize) + (1 - p) * u(0)
    (u(sure), eu, -r * math.log(-eu))
  }

  /** The r at which 100 for sure is as good as [0.5, 500; 0.5, 0] with U(x) = -exp(-x / r). */
  def indifferenceR: Double = {
    def u(x: Double, r: Double): Double = -math.exp(-x / r)
    root(r => u(100, r) - 0.5 * u(500, r) - 0.5 * u(0, r), 10, 10000)
  }

  // 16-Making-Simple-Decisions/ex_14
  "ch16_ex14: with R = 500 the sure 500 beats the lottery, and R = 152.38 makes 100 for sure as good as it" in {
    val (sure, lottery, ce) = exponentialLottery(500, 500, 0.6, 5000)
    (round(sure, 4), round(lottery, 4)) must beEqualTo((-0.3679, -0.4)) // as in the community answer
    (sure > lottery, math.round(ce)) must beEqualTo((true, 458L)) // as in the community answer
    (round(indifferenceR, 2), round(math.exp(-100 / indifferenceR), 4)) must beEqualTo((152.38, 0.5188)) // as in the community answer
  }

  // 16-Making-Simple-Decisions/ex_15
  "ch16_ex15: with R = 400 the sure 400 beats the lottery, and R = 152 makes 100 for sure as good as it" in {
    val (sure, lottery, ce) = exponentialLottery(400, 400, 0.6, 5000)
    (round(sure, 4), round(lottery, 4)) must beEqualTo((-0.3679, -0.4)) // as in the community answer
    (sure > lottery, math.round(ce)) must beEqualTo((true, 367L)) // as in the community answer
    math.round(indifferenceR) must beEqualTo(152L) // as in the community answer
  }

  // 16-Making-Simple-Decisions/ex_16
  "ch16_ex16: the two games have the same mean, and the less risky one is preferred with a concave utility" in {
    val game1 = List((0.5, 100.0), (0.5, 0.0))
    val game2 = List((0.25, 100.0), (0.5, 50.0), (0.25, 0.0))
    def mean(g: List[(Double, Double)]): Double     = g.map { case (p, x) => p * x }.sum
    def variance(g: List[(Double, Double)]): Double = g.map { case (p, x) => p * (x - mean(g)) * (x - mean(g)) }.sum
    (mean(game1), mean(game2)) must beEqualTo((50.0, 50.0)) // as in the community answer
    (variance(game1), variance(game2)) must beEqualTo((2500.0, 1250.0)) // as in the community answer
    def eu(g: List[(Double, Double)], u: Double => Double): Double = g.map { case (p, x) => p * u(x) }.sum
    List[Double => Double](math.sqrt, x => math.log(1 + x)).forall(u => eu(game2, u) > eu(game1, u)) must beTrue
    eu(game2, x => x * x) must beLessThan(eu(game1, x => x * x))
  }

  // 16-Making-Simple-Decisions/ex_17
  "ch16_ex17: the value function orders the outcomes, and only the pair of attributes 1 and 3 is not independent" in {
    val g                         = Map((0, 0) -> 0, (0, 1) -> 1, (1, 1) -> 2, (1, 0) -> 3)
    def v(x: List[Int]): Int      = 4 * x(0) + g((x(1), x(2)))
    val outcomes                  = for { a <- List(0, 1); b <- List(0, 1); c <- List(0, 1) } yield List(a, b, c)
    outcomes.sortBy(v) must beEqualTo(
      List(List(0, 0, 0), List(0, 0, 1), List(0, 1, 1), List(0, 1, 0), List(1, 0, 0), List(1, 0, 1), List(1, 1, 1), List(1, 1, 0))
    ) // as in the community answer
    // is the order of the outcomes that differ only on the pair the same for every value of the third attribute?
    def preferentiallyIndependent(i: Int, j: Int): Boolean = {
      val k = 3 - i - j
      def order(z: Int): List[(Int, Int)] =
        (for { a <- List(0, 1); b <- List(0, 1) } yield (a, b)).sortBy {
          case (a, b) => v(List(0, 1, 2).map(n => if (n == i) a else if (n == j) b else z))
        }
      k >= 0 && order(0) == order(1)
    }
    (preferentiallyIndependent(0, 1), preferentiallyIndependent(1, 2)) must beEqualTo((true, true)) // as in the community answer
    preferentiallyIndependent(0, 2) must beFalse // as in the community answer
  }

  // 16-Making-Simple-Decisions/ex_11
  "ch16_ex11: the exponential utility with a certainty equivalent of 3000 for [0.5, 10000; 0.5, 0] has R = 5550" in {
    val m2                           = 10000.0
    def u(x: Double, r: Double): Double = (1 - math.exp(-x / r)) / (1 - math.exp(-m2 / r))
    val r                            = root(r => u(3000, r) - 0.5, 100, 1e6)
    math.round(r / 10) * 10 must beEqualTo(5550L) // as in the community answer
    List(500.0 -> 0.10, 1000.0 -> 0.20, 2000.0 -> 0.36, 3000.0 -> 0.50, 5000.0 -> 0.71, 7500.0 -> 0.89).forall {
      case (m, p) => round(u(m, r), 2) == p
    } must beTrue // as in the community answer
  }

  // 16-Making-Simple-Decisions/ex_20
  "ch16_ex20: a decision network takes the action of maximal expected utility, and every VPI is nonnegative" in {
    val (weather, forecast, traffic) =
      (RandomVariable.boolean("Rain"), RandomVariable.boolean("RainForecast"), RandomVariable.boolean("Traffic"))
    val bn = BayesNet(
      List(
        BayesNode.boolean(weather, Nil, Map(List.empty[Boolean] -> 0.3)),
        BayesNode.boolean(forecast, List(weather), Map(List(true) -> 0.8, List(false) -> 0.1)),
        BayesNode.boolean(traffic, List(weather), Map(List(true) -> 0.6, List(false) -> 0.2))
      )
    )
    // take the umbrella or not
    val dn = DecisionNetwork[Boolean, Boolean](
      bn,
      List(true, false),
      List(weather),
      (umbrella, s) => if (s(weather)) { if (umbrella) 70.0 else 0.0 } else { if (umbrella) 20.0 else 100.0 }
    )
    val e: Event[Boolean] = Map.empty
    val eus               = dn.actions.map(a => a -> dn.expectedUtility(a, e)).toMap
    eus(false) must beCloseTo(0.7 * 100.0, 1e-9)
    eus(true) must beCloseTo(0.3 * 70.0 + 0.7 * 20.0, 1e-9)
    dn.bestAction(e) must beEqualTo(false)
    List(weather, forecast, traffic).forall(v => dn.vpi(v, e) >= -1e-9) must beTrue
    // as in the community answer, on its oil field: drill (true) or pass, with a survey
    val (oil, survey) = (RandomVariable.boolean("Oil"), RandomVariable.boolean("Survey"))
    val field = BayesNet(List(
      BayesNode.boolean(oil, Nil, Map(List.empty[Boolean] -> 0.4)),
      BayesNode.boolean(survey, List(oil), Map(List(true) -> 0.9, List(false) -> 0.2))
    ))
    val drilling = DecisionNetwork[Boolean, Boolean](field, List(true, false), List(oil),
      (drill, w) => if (drill) { if (w(oil)) 30.0 else -20.0 } else 0.0)
    drilling.expectedUtility(true, e) must beCloseTo(0.0, 1e-12)
    drilling.expectedUtility(false, e) must beEqualTo(0.0)
    drilling.vpi(survey, e) must beCloseTo(8.4, 1e-9)
    drilling.vpi(oil, e) must beCloseTo(12.0, 1e-9)
    (drilling.bestAction(Map(survey -> true)), drilling.bestAction(Map(survey -> false))) must beEqualTo((true, false))
    EnumerationAsk(oil, Map(survey -> true), field)(true) must beCloseTo(0.75, 1e-12)
    dn.vpi(weather, e) must beGreaterThan(dn.vpi(traffic, e))
    // the agent asks for the forecast when it costs less than its value, and decides when it costs more
    val cheap  = new InformationGatheringAgent[Boolean, Boolean](dn, List(forecast), _ => 1.0)
    val costly = new InformationGatheringAgent[Boolean, Boolean](dn, List(forecast), _ => 1000.0)
    cheap.agentFunction(e, Map.empty)._1 must beEqualTo(Request[Boolean, Boolean](forecast))
    costly.agentFunction(e, Map.empty)._1 must beEqualTo(Decide[Boolean, Boolean](false))
  }

  // 16-Making-Simple-Decisions/ex_21
  "ch16_ex21: buying the book has the larger expected utility, 1620 against 1300" in {
    val (buy, mastered, passed) = (RandomVariable.boolean("B"), RandomVariable.boolean("M"), RandomVariable.boolean("P"))
    val bn = BayesNet(
      List(
        // the decision, as a root whose value is always given as evidence
        BayesNode.boolean(buy, Nil, Map(List.empty[Boolean] -> 0.5)),
        BayesNode.boolean(mastered, List(buy), Map(List(true) -> 0.9, List(false) -> 0.7)),
        BayesNode.boolean(
          passed,
          List(buy, mastered),
          Map(List(true, true) -> 0.9, List(true, false) -> 0.5, List(false, true) -> 0.8, List(false, false) -> 0.3)
        )
      )
    )
    val dn = DecisionNetwork[Boolean, Boolean](
      bn,
      List(true, false),
      List(passed),
      (b, s) => (if (b) -100.0 else 0.0) + (if (s(passed)) 2000.0 else 0.0)
    )
    def eu(b: Boolean): Double = dn.expectedUtility(b, Map(buy -> b))
    eu(true) must beCloseTo(-100 + 2000 * (0.9 * 0.9 + 0.1 * 0.5), 1e-9)
    eu(false) must beCloseTo(2000 * (0.7 * 0.8 + 0.3 * 0.3), 1e-9)
    List(true, false).maxBy(eu) must beEqualTo(true)
    // as in the community answer
    eu(true) must beCloseTo(1620.0, 1e-9)
    eu(false) must beCloseTo(1300.0, 1e-9)
    EnumerationAsk(passed, Map(buy -> true), bn)(true) must beCloseTo(0.86, 1e-12)
    EnumerationAsk(passed, Map(buy -> false), bn)(true) must beCloseTo(0.65, 1e-12)
  }

  // 16-Making-Simple-Decisions/ex_23
  "ch16_ex23: the test of the car updates the quality by Bayes' rule, and its VPI is the gain of deciding after it" in {
    val (good, pass) = (RandomVariable.boolean("Good"), RandomVariable.boolean("Pass"))
    val bn = BayesNet(
      List(
        BayesNode.boolean(good, Nil, Map(List.empty[Boolean] -> 0.7)),
        BayesNode.boolean(pass, List(good), Map(List(true) -> 0.8, List(false) -> 0.35))
      )
    )
    EnumerationAsk(good, Map(pass -> true), bn)(true) must beCloseTo(0.56 / (0.56 + 0.3 * 0.35), 1e-12)
    EnumerationAsk(good, Map(pass -> false), bn)(true) must beCloseTo(0.14 / (0.14 + 0.3 * 0.65), 1e-12)
    val dn = DecisionNetwork[Boolean, Boolean](
      bn,
      List(true, false),
      List(good),
      (buy, s) => if (!buy) 0.0 else if (s(good)) 2000.0 - 1500.0 else 2000.0 - 1500.0 - 700.0
    )
    val none: Event[Boolean] = Map.empty
    dn.meu(none) must beCloseTo(0.7 * 500 + 0.3 * -200, 1e-9)
    val pPass   = 0.7 * 0.8 + 0.3 * 0.35
    val withTest = pPass * dn.meu(Map(pass -> true)) + (1 - pPass) * dn.meu(Map(pass -> false))
    dn.vpi(pass, none) must beCloseTo(withTest - dn.meu(none), 1e-9)
    // the car is worth buying after either outcome, so the test is worth nothing
    dn.vpi(pass, none) must beCloseTo(0.0, 1e-9)
    // as in the community answer
    pPass must beCloseTo(0.665, 1e-12)
    (math.round(EnumerationAsk(good, Map(pass -> true), bn)(true) * 10000), math.round(EnumerationAsk(good, Map(pass -> false), bn)(true) * 10000)) must
      beEqualTo((8421L, 4179L))
    dn.expectedUtility(true, Map(pass -> true)) must beCloseTo(259 / 0.665, 1e-9)
    dn.expectedUtility(true, Map(pass -> false)) must beCloseTo(31 / 0.335, 1e-9)
    (math.round(259 / 0.665 * 100), math.round(31 / 0.335 * 100)) must beEqualTo((38947L, 9254L))
  }

  import Exercises16Partial._

  // 16-Making-Simple-Decisions/ex_18
  "ch16_ex18: the action-utility form of the airport diagram gives the same expected utilities and site" in {
    val roots = EnumerationAsk.jointAsk(List(airTraffic, litigation, construction), noEvidence, airportNet(baseParams, "A"))
    // U(site, roots): the outcomes summed out given their parents
    def actionUtility(site: String, ev: Event[Boolean]): Double =
      EnumerationAsk.jointAsk(outcomes, ev, airportNet(baseParams, site)).map { case (o, p) => p * utility(weights)(o) }.sum
    val byActionUtility = sites.map(s => s -> roots.map { case (ev, p) => p * actionUtility(s, ev) }.sum).toMap
    val byOutcome       = siteEUs(baseParams, weights, noEvidence)
    sites.forall(s => math.abs(byActionUtility(s) - byOutcome(s)) < 1e-9) must beTrue
    bestSite(byActionUtility) must beEqualTo(bestSite(byOutcome))
    // as in the community answer, on its diagram: the expected utilities of S1, S2, S3 and the VPIs of the traffic, the
    // litigation and the construction
    List(
      (AnswerAirport(), List(-2704.0, -2744.5, -3020.0), List(37.0, 50.85, 0.0)),
      (AnswerAirport(noiseScale = 0.5), List(-2419.0, -2668.5, -3010.5), List(0.0, 0.0, 0.0)),
      (AnswerAirport(noiseWeight = 30), List(-3844.0, -3048.5, -3058.0), List(46.0, 39.15, 104.4))
    ).forall {
      case (model, eus, vpis) =>
        AnswerAirport.sites.zip(eus).forall { case (site, u) => math.abs(AnswerAirport.eu(model, site) - u) < 1e-9 } &&
        (0 to 2).zip(vpis).forall { case (i, v) => math.abs(AnswerAirport.vpi(model, i) - v) < 1e-9 }
    } must beTrue
    val model = AnswerAirport()
    model.utility("S1", 300, litigated = true, constructed = true) must beCloseTo(-3680.0, 1e-9)
    AnswerAirport.eu(model, "S1", _._1 == 300) must beCloseTo(-3100.0, 1e-9)
    AnswerAirport.eu(model, "S2", _._1 == 300) must beCloseTo(-2915.0, 1e-9)
    // the traffic coefficients a = 15 r + 0.1 n of the table
    AnswerAirport.sites.zip(List(3.6, 1.55, 1.0)).forall {
      case (site, a) =>
        math.abs(model.utility(site, 200, litigated = false, constructed = false) -
          model.utility(site, 100, litigated = false, constructed = false) + 100 * a) < 1e-9
    } must beTrue
  }

  // 16-Making-Simple-Decisions/ex_19
  "ch16_ex19: the expected utility of the best site is linear in every CPT entry, and most sensitive to the deaths" in {
    val best = bestSite(siteEUs(baseParams, weights, noEvidence))
    val eu0  = siteEUs(baseParams, weights, noEvidence)(best)
    def perturbed(key: String, d: Double): Double =
      siteEUs(baseParams.updated(key, baseParams(key) + d), weights, noEvidence)(best) - eu0
    val changes = baseParams.keys.toList.sorted.map(k => (k, perturbed(k, 0.01), perturbed(k, 0.02)))
    changes.forall { case (_, d1, d2) => math.abs(d2 - 2 * d1) < 1e-9 } must beTrue
    changes.forall { case (k, d1, _) => !sites.exists(s => s != best && k.startsWith(s + ".")) || math.abs(d1) < 1e-12 } must
      beTrue
    val top = changes.maxBy(c => math.abs(c._2))
    math.abs(top._2) must beGreaterThan(0.0)
    List("AirTraffic", s"$best.Deaths.T", s"$best.Deaths.F") must contain(top._1)
    // as in the community answer: derivatives of MEU = EU(S1) with respect to the CPT entries, on the diagram of the
    // answer
    val h   = 1e-6
    val meu = AnswerAirport.meu(AnswerAirport())
    meu must beCloseTo(-2704.0, 1e-9)
    def slope(model: AnswerAirport): Double = (AnswerAirport.meu(model) - meu) / h
    def close(a: Double, b: Double): Boolean = math.abs(a - b) <= 1e-5 * math.abs(b)
    close(slope(AnswerAirport(litigation = 0.3 + h)), -600) must beTrue
    close(slope(AnswerAirport(construction = 0.2 + h)), -200) must beTrue
    close(slope(AnswerAirport(traffic = Map(100 -> (0.3 - h), 200 -> 0.5, 300 -> (0.2 + h)))), -720) must beTrue
    close(slope(AnswerAirport(traffic = Map(100 -> (0.3 - h), 200 -> (0.5 + h), 300 -> 0.2))), -360) must beTrue
    close(slope(AnswerAirport(traffic = Map(100 -> 0.3, 200 -> (0.5 - h), 300 -> (0.2 + h)))), -360) must beTrue
    List(100 -> -450.0, 200 -> -750.0, 300 -> -300.0).forall {
      case (t, derivative) =>
        close(slope(AnswerAirport(deaths = Map(("S1", t) -> (0.04 * t / 100 + h)))), derivative) &&
        math.abs(slope(AnswerAirport(deaths = Map(("S2", t) -> (0.05 * t / 100 + h))))) < 1e-6
    } must beTrue
    // how far each entry must move before S2 becomes the best site
    def bestOf(model: AnswerAirport): String = AnswerAirport.sites.maxBy(s => AnswerAirport.eu(model, s))
    (bestOf(AnswerAirport(litigation = 0.434)), bestOf(AnswerAirport(litigation = 0.436))) must beEqualTo(("S1", "S2"))
    (bestOf(AnswerAirport(deaths = Map(("S1", 200) -> 0.134))), bestOf(AnswerAirport(deaths = Map(("S1", 200) -> 0.135)))) must
      beEqualTo(("S1", "S2"))
    bestOf(AnswerAirport(traffic = Map(100 -> 0.202, 200 -> 0.5, 300 -> 0.298))) must beEqualTo("S1")
    bestOf(AnswerAirport(traffic = Map(100 -> 0.2, 200 -> 0.5, 300 -> 0.3))) must beEqualTo("S2")
    List(0.0, 0.5, 1.0).forall(pc => bestOf(AnswerAirport(construction = pc)) == "S1") must beTrue
  }

  // 16-Making-Simple-Decisions/ex_22
  "ch16_ex22: airport siting: the best site, the site when noise weighs three times more, and nonnegative VPIs" in {
    val eus = siteEUs(baseParams, weights, noEvidence)
    eus("A") must beCloseTo(-(10 * 0.75 + 200 * 0.015 + 40 * 0.268), 1e-9)
    bestSite(eus) must beEqualTo("A")
    bestSite(siteEUs(baseParams, weights.updated("noise", 30.0), noEvidence)) must beEqualTo("B")
    List(airTraffic, litigation, construction).forall(x => airportVPI(x) >= -1e-12) must beTrue
  }

  // 16-Making-Simple-Decisions/ex_24
  "ch16_ex24: the value of information is nonnegative and order independent, but not submodular" in {
    val random = new Random(1624L)
    def r(): Double = math.round(random.nextDouble() * 98 + 1) / 100.0
    val List(d, s, x, y, o) = List("D", "S", "X", "Y", "O").map(RandomVariable.boolean)
    List.fill(10) {
      val bn = BayesNet(List(
        BayesNode.boolean(d, Nil, Map(List.empty[Boolean] -> 0.5)),
        BayesNode.boolean(s, Nil, Map(List.empty[Boolean] -> r())),
        BayesNode.boolean(x, List(s), Map(List(true) -> r(), List(false) -> r())),
        BayesNode.boolean(y, List(s), Map(List(true) -> r(), List(false) -> r())),
        BayesNode.boolean(o, List(d, s), Map(List(true, true) -> r(), List(true, false) -> r(), List(false, true) -> r(),
          List(false, false) -> r()))
      ))
      val u = Vector.fill(4)(r() * 10)
      val utility = (a: Boolean, out: Boolean) => u((if (a) 2 else 0) + (if (out) 1 else 0))
      def vpi(observed: List[RandomVariable[Boolean]], e: Event[Boolean]): Double = vpiSet(bn, d, o, utility, observed, e)
      val (vx, vy, vxy, vyx) = (vpi(List(x), noEvidence), vpi(List(y), noEvidence), vpi(List(x, y), noEvidence), vpi(List(y, x), noEvidence))
      val px = EnumerationAsk(x, noEvidence, bn)
      val py = EnumerationAsk(y, noEvidence, bn)
      val yAfterX = List(true, false).map(xv => px(xv) * vpi(List(y), Map(x -> xv))).sum
      val xAfterY = List(true, false).map(yv => py(yv) * vpi(List(x), Map(y -> yv))).sum
      List(vx, vy, vxy).forall(_ >= -1e-12) && math.abs(vxy - vyx) < 1e-9 && math.abs(vx + yAfterX - (vy + xAfterY)) < 1e-9
    }.forall(b => b) must beTrue
    // guessing Z = X xor Y: X alone is worth nothing, X after Y everything
    val z = RandomVariable.boolean("Z")
    val xor = BayesNet(List(
      BayesNode.boolean(d, Nil, Map(List.empty[Boolean] -> 0.5)),
      BayesNode.boolean(x, Nil, Map(List.empty[Boolean] -> 0.5)),
      BayesNode.boolean(y, Nil, Map(List.empty[Boolean] -> 0.5)),
      BayesNode.boolean(z, List(x, y), Map(List(true, true) -> 0.0, List(true, false) -> 1.0, List(false, true) -> 1.0,
        List(false, false) -> 0.0))
    ))
    val guess = (a: Boolean, out: Boolean) => if (a == out) 1.0 else 0.0
    def f(observed: List[RandomVariable[Boolean]]): Double = vpiSet(xor, d, z, guess, observed, noEvidence)
    val (gainAlone, gainAfterY) = (f(List(x)) - f(Nil), f(List(x, y)) - f(List(y)))
    gainAlone must beCloseTo(0.0, 1e-12)
    gainAfterY must beCloseTo(0.5, 1e-12)
    // as in the community answer
    def xorMeu(ev: Event[Boolean]): Double =
      List(true, false).map(a => EnumerationAsk.jointAsk(List(z), ev + (d -> a), xor).map { case (o, p) => p * guess(a, o(z)) }.sum).max
    xorMeu(noEvidence) must beCloseTo(0.5, 1e-12)
    xorMeu(Map(x -> true)) must beCloseTo(0.5, 1e-12)
    f(List(x)) must beCloseTo(0.0, 1e-12)
    f(List(y)) must beCloseTo(0.0, 1e-12)
    f(List(x, y)) must beCloseTo(0.5, 1e-12)
  }
}

/** The airport-siting model and the values of information of the exercises of chapter 16. */
object Exercises16Partial {

  /** The airport diagram of the community answer of exercises 16.18 and 16.19, with the Deaths node summed out: the
    * distribution of the traffic, P(litigation), P(construction), the weight and the scale of the noise, and P(deaths)
    * for some (site, traffic), the others being r(site) traffic / 100.
    */
  final case class AnswerAirport(
      traffic: Map[Int, Double] = Map(100 -> 0.3, 200 -> 0.5, 300 -> 0.2),
      litigation: Double = 0.3,
      construction: Double = 0.2,
      noiseWeight: Double = 10,
      noiseScale: Double = 1.0,
      deaths: Map[(String, Int), Double] = Map.empty
  ) {
    def utility(site: String, t: Int, litigated: Boolean, constructed: Boolean): Double = {
      val base = Map("S1" -> 1800.0, "S2" -> 2300.0, "S3" -> 2600.0)
      val lit  = Map("S1" -> 600.0, "S2" -> 300.0, "S3" -> 100.0)
      val con  = Map("S1" -> 200.0, "S2" -> 300.0, "S3" -> 1000.0)
      val (r, n) = (Map("S1" -> 0.04, "S2" -> 0.05, "S3" -> 0.06), Map("S1" -> 30.0, "S2" -> 8.0, "S3" -> 1.0))
      val dead  = 150 * deaths.getOrElse((site, t), r(site) * t / 100)
      val noise = noiseScale * n(site) * t / 100
      -(base(site) + lit(site) * (if (litigated) 1 else 0) + con(site) * (if (constructed) 1 else 0) + 10 * dead + noiseWeight * noise)
    }
    /** The worlds (traffic, litigation, construction) with their probabilities. */
    val worlds: List[((Int, Boolean, Boolean), Double)] = for {
      (t, pt) <- traffic.toList
      lit     <- List(true, false)
      con     <- List(true, false)
    } yield ((t, lit, con), pt * (if (lit) litigation else 1 - litigation) * (if (con) construction else 1 - construction))
  }

  object AnswerAirport {
    val sites: List[String] = List("S1", "S2", "S3")
    def eu(m: AnswerAirport, site: String, given: ((Int, Boolean, Boolean)) => Boolean = _ => true): Double = {
      val weighted = m.worlds.filter(w => given(w._1))
      weighted.map { case ((t, l, c), p) => p * m.utility(site, t, l, c) }.sum / weighted.map(_._2).sum
    }
    def meu(m: AnswerAirport, given: ((Int, Boolean, Boolean)) => Boolean = _ => true): Double = sites.map(eu(m, _, given)).max
    /** The VPI of the chance node at position index (0 traffic, 1 litigation, 2 construction). */
    def vpi(m: AnswerAirport, index: Int): Double = {
      def component(w: (Int, Boolean, Boolean)): Any = w.productElement(index)
      m.worlds.map(w => component(w._1)).distinct.map { x =>
        m.worlds.filter(w => component(w._1) == x).map(_._2).sum * meu(m, w => component(w) == x)
      }.sum - meu(m)
    }
  }
  val noEvidence: Event[Boolean] = Map.empty

  val List(airTraffic, litigation, construction, noise, deaths, cost) =
    List("AirTraffic", "Litigation", "Construction", "Noise", "Deaths", "Cost").map(RandomVariable.boolean)

  val outcomes: List[RandomVariable[Boolean]] = List(noise, deaths, cost)
  val sites: List[String]                     = List("A", "B", "C")

  /** The probabilities of the model by name: the roots, and for each site P(high | parents) of its outcomes. */
  val baseParams: Map[String, Double] = Map(
    "AirTraffic" -> 0.5, "Litigation" -> 0.3, "Construction" -> 0.4,
    "A.Noise.T" -> 0.9, "A.Noise.F" -> 0.6, "A.Deaths.T" -> 0.02, "A.Deaths.F" -> 0.01,
    "A.Cost.TT" -> 0.5, "A.Cost.TF" -> 0.3, "A.Cost.FT" -> 0.4, "A.Cost.FF" -> 0.1,
    "B.Noise.T" -> 0.5, "B.Noise.F" -> 0.2, "B.Deaths.T" -> 0.03, "B.Deaths.F" -> 0.02,
    "B.Cost.TT" -> 0.7, "B.Cost.TF" -> 0.5, "B.Cost.FT" -> 0.6, "B.Cost.FF" -> 0.3,
    "C.Noise.T" -> 0.3, "C.Noise.F" -> 0.1, "C.Deaths.T" -> 0.05, "C.Deaths.F" -> 0.03,
    "C.Cost.TT" -> 0.9, "C.Cost.TF" -> 0.7, "C.Cost.FT" -> 0.8, "C.Cost.FF" -> 0.5
  )

  val weights: Map[String, Double] = Map("noise" -> 10.0, "deaths" -> 200.0, "cost" -> 40.0)

  private def flag(b: Boolean): String = if (b) "T" else "F"

  def airportNet(p: Map[String, Double], site: String): BayesNet[Boolean] = {
    def root(v: RandomVariable[Boolean]) = BayesNode.boolean(v, Nil, Map(List.empty[Boolean] -> p(v.name)))
    def one(v: RandomVariable[Boolean]) =
      BayesNode.boolean(v, List(airTraffic), List(true, false).map(t => List(t) -> p(s"$site.${v.name}.${flag(t)}")).toMap)
    val costTable = (for { l <- List(true, false); c <- List(true, false) } yield List(l, c) -> p(s"$site.Cost.${flag(l)}${flag(c)}")).toMap
    BayesNet(List(root(airTraffic), root(litigation), root(construction), one(noise), one(deaths),
      BayesNode.boolean(cost, List(litigation, construction), costTable)))
  }

  def utility(w: Map[String, Double])(e: Event[Boolean]): Double =
    -(w("noise") * (if (e(noise)) 1 else 0) + w("deaths") * (if (e(deaths)) 1 else 0) + w("cost") * (if (e(cost)) 1 else 0))

  /** The expected utility of each site given the evidence, in the outcome-utility form. */
  def siteEUs(p: Map[String, Double], w: Map[String, Double], e: Event[Boolean]): Map[String, Double] =
    sites.map { s =>
      s -> EnumerationAsk.jointAsk(outcomes, e, airportNet(p, s)).map { case (o, q) => q * utility(w)(o) }.sum
    }.toMap

  def bestSite(eus: Map[String, Double]): String = sites.reduce((a, b) => if (eus(b) > eus(a)) b else a)

  def airportVPI(x: RandomVariable[Boolean]): Double = {
    def meu(e: Event[Boolean]): Double = siteEUs(baseParams, weights, e).values.max
    val px = EnumerationAsk(x, noEvidence, airportNet(baseParams, "A"))
    List(true, false).map(v => px(v) * meu(Map(x -> v))).sum - meu(noEvidence)
  }

  /** The value of observing a set of variables before deciding: the decision is a root of the network and the
    * utility depends on the decision and on the outcome.
    */
  def vpiSet(
      bn: BayesNet[Boolean],
      decision: RandomVariable[Boolean],
      outcome: RandomVariable[Boolean],
      utility: (Boolean, Boolean) => Double,
      observed: List[RandomVariable[Boolean]],
      e: Event[Boolean]
  ): Double = {
    def meu(ev: Event[Boolean]): Double =
      List(true, false).map { a =>
        EnumerationAsk.jointAsk(List(outcome), ev + (decision -> a), bn).map { case (o, p) => p * utility(a, o(outcome)) }.sum
      }.max
    val observations =
      if (observed.isEmpty) List((e, 1.0)) else EnumerationAsk.jointAsk(observed, e, bn)
    observations.map { case (ev, p) => p * meu(ev) }.sum - meu(e)
  }
}
