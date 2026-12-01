package aima.core.exercises

import aima.core.probability.decision.{Decide, DecisionNetwork, InformationGatheringAgent, Request}
import aima.core.probability.{BayesNet, BayesNode, EnumerationAsk, Event, RandomVariable}
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering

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
}
