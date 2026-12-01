package aima.core.probability.decision

import aima.core.probability.{BayesNet, BayesNode, Event, RandomVariable}
import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class InformationGatheringAgentSpec extends Specification {
  // rain has prior 0.3, and the forecast predicts it with P(forecast | rain) = 0.8, P(forecast | no rain) = 0.1
  val rain: RandomVariable[Boolean]     = RandomVariable.boolean("Rain")
  val forecast: RandomVariable[Boolean] = RandomVariable.boolean("Forecast")

  val network: DecisionNetwork[Boolean, String] = DecisionNetwork(
    BayesNet(
      List(
        BayesNode.boolean(rain, Nil, Map(List.empty[Boolean] -> 0.3)),
        BayesNode.boolean(forecast, List(rain), Map(List(true) -> 0.8, List(false) -> 0.1))
      )
    ),
    List("umbrella", "none"),
    List(rain),
    (action: String, outcome: Event[Boolean]) =>
      (action, outcome(rain)) match {
        case ("umbrella", true) => 70.0
        case ("umbrella", _)    => 80.0
        case (_, true)          => 0.0
        case _                  => 100.0
      }
  )

  "A decision network" should {
    "take the umbrella without information" in {
      (network.bestAction(Map.empty) must_== "umbrella") and (network.meu(Map.empty) must beCloseTo(77.0 +/- 1e-9))
    }
    "give the forecast a VPI of 8.4" in {
      network.vpi(forecast, Map.empty) must beCloseTo(8.4 +/- 1e-9)
    }
  }

  "The information-gathering agent" should {
    "request the forecast when it costs less than its VPI, then act on it" in {
      val agent              = new InformationGatheringAgent(network, List(forecast), (_: RandomVariable[Boolean]) => 1.0)
      val (first, evidence)  = agent.agentFunction(Map.empty, Map.empty)
      val (second, _)        = agent.agentFunction(Map(forecast -> false), evidence)
      val (third, _)         = agent.agentFunction(Map(forecast -> true), evidence)
      (first must_== Request[Boolean, String](forecast)) and
        (second must_== Decide[Boolean, String]("none")) and
        (third must_== Decide[Boolean, String]("umbrella"))
    }
    "act at once when the forecast costs more than its VPI" in {
      val agent = new InformationGatheringAgent(network, List(forecast), (_: RandomVariable[Boolean]) => 10.0)
      agent.agentFunction(Map.empty, Map.empty)._1 must_== Decide[Boolean, String]("umbrella")
    }
  }
}
