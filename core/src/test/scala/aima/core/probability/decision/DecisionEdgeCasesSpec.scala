package aima.core.probability.decision

import aima.core.probability.{BayesNet, BayesNode, Event, RandomVariable}
import org.specs2.mutable.Specification

/** The edge cases of decision networks and of the information-gathering agent: a single action, a certain outcome,
  * actions of the same expected utility, nothing to observe, and information worth exactly its cost.
  *
  * @author Donato Meoli
  */
class DecisionEdgeCasesSpec extends Specification {
  val sunny: RandomVariable[Boolean] = RandomVariable.boolean("Sunny")
  val noEvidence: Event[Boolean]     = Map.empty

  // a picnic is worth 10 in the sun and -5 otherwise, any other action 3
  def network(actions: List[String], pSunny: Double = 1.0): DecisionNetwork[Boolean, String] =
    DecisionNetwork[Boolean, String](
      BayesNet(List(BayesNode.boolean(sunny, Nil, Map(List.empty[Boolean] -> pSunny)))),
      actions,
      List(sunny),
      (a, outcome) => if (a == "picnic") (if (outcome(sunny)) 10.0 else -5.0) else 3.0
    )

  "A decision network" should {
    "choose its only action" in {
      network(List("museum")).bestAction(noEvidence) must_== "museum"
    }
    "give a certain outcome the expected utility of that outcome" in {
      (network(List("picnic")).expectedUtility("picnic", noEvidence) must beCloseTo(10.0, 1e-12)) and
        (network(List("museum", "picnic")).meu(noEvidence) must beCloseTo(10.0, 1e-12))
    }
    "choose the first of two actions of the same expected utility" in {
      network(List("museum", "library")).bestAction(noEvidence) must_== "museum"
    }
  }

  "The information-gathering agent" should {
    "decide at once with nothing to observe" in {
      val agent = new InformationGatheringAgent[Boolean, String](network(List("museum", "picnic")), Nil, _ => 1.0)
      agent.agentFunction(noEvidence, noEvidence)._1 must_== Decide[Boolean, String]("picnic")
    }
    "decide rather than request information whose value equals its cost, and request it when it costs less" in {
      // with P(sunny) = 0.5 the museum is worth 3 and the picnic 2.5, while knowing the weather is worth
      // 0.5 * 10 + 0.5 * 3 = 6.5, so the value of perfect information is 3.5
      def agent(cost: Double) =
        new InformationGatheringAgent[Boolean, String](network(List("museum", "picnic"), 0.5), List(sunny), _ => cost)
      (agent(3.5).agentFunction(noEvidence, noEvidence)._1 must_== Decide[Boolean, String]("museum")) and
        (agent(3.4).agentFunction(noEvidence, noEvidence)._1 must_== Request[Boolean, String](sunny))
    }
  }
}
