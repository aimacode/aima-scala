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

  def candy(): Boolean = {
    val (flavor, shape, wrapper) =
      (RandomVariable.boolean("Strawberry"), RandomVariable.boolean("Round"), RandomVariable.boolean("RedWrapper"))
    val bn = BayesNet(
      List(
        BayesNode.boolean(flavor, Nil, Map(List.empty[Boolean] -> 0.75)),
        BayesNode.boolean(shape, List(flavor), Map(List(true) -> 0.7, List(false) -> 0.1)),
        BayesNode.boolean(wrapper, List(flavor), Map(List(true) -> 0.7, List(false) -> 0.1))
      )
    )
    val red        = 0.75 * 0.7 + 0.25 * 0.1
    val strawberry = 0.75 * 0.7 * 0.7 / (0.75 * 0.7 * 0.7 + 0.25 * 0.1 * 0.1)
    math.abs(EnumerationAsk(wrapper, Map.empty[RandomVariable[Boolean], Boolean], bn)(true) - red) < 1e-12 &&
    math.abs(EnumerationAsk(flavor, Map(shape -> true, wrapper -> true), bn)(true) - strawberry) < 1e-12 &&
    math.abs(red - 0.55) < 1e-12
  }

  // 16-Making-Simple-Decisions/ex_6
  "ch16_ex6: P(red wrapper) and P(strawberry | round, red) on the candy network are the sums and ratios of its CPTs" in {
    candy() must beTrue
  }

  // 16-Making-Simple-Decisions/ex_7
  "ch16_ex7: P(red wrapper) and P(strawberry | round, red) on the candy network are the sums and ratios of its CPTs" in {
    candy() must beTrue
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
  }
}

/** The airport-siting model and the values of information of the exercises of chapter 16. */
object Exercises16Partial {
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
