package aima.core.learning.reinforcement

import org.specs2.mutable.Specification

import scala.util.Random

/** The edge cases of the reinforcement learning agents: a trial that starts in a terminal state, a single step to the
  * goal, a discount of 0, no trials and ties between actions.
  *
  * @author Donato Meoli
  */
class ReinforcementEdgeCasesSpec extends Specification {

  // from s, the only action go reaches the terminal state goal; the rewards are -1 in s and 10 in goal
  def chain(start: String): RLEnvironment[String, String] = RLEnvironment[String, String](
    List("s", "goal"),
    start,
    s => if (s == "s") List("go") else Nil,
    (_, _) => List(("goal", 1.0)),
    s => if (s == "s") -1.0 else 10.0,
    _ == "goal"
  )
  val oneStep: RLEnvironment[String, String]    = chain("s")
  val atTheGoal: RLEnvironment[String, String]  = chain("goal")
  val policy: Map[String, String]               = Map("s" -> "go")
  val isGoal: String => Boolean                 = _ == "goal"
  val twoActions: String => List[String]        = s => if (s == "s") List("left", "right") else Nil

  "The passive ADP agent" should {
    "learn U(s) = R(s) + U(goal) on a single step" in {
      val state = oneStep.runTrials(new PassiveADPAgent[String, String](policy, isGoal, 1.0), PassiveADPAgentState[String, String], 3, new Random(1L))
      (state.u("s") must beCloseTo(9.0, 1e-9)) and (state.u("goal") must beCloseTo(10.0, 1e-9))
    }
    "learn the rewards as the utilities without discount" in {
      val state = oneStep.runTrials(new PassiveADPAgent[String, String](policy, isGoal, 0.0), PassiveADPAgentState[String, String], 3, new Random(2L))
      (state.u("s") must beCloseTo(-1.0, 1e-9)) and (state.u("goal") must beCloseTo(10.0, 1e-9))
    }
  }

  "The passive TD agent" should {
    "end at once a trial that starts in a terminal state" in {
      val agent             = new PassiveTDAgent[String, String](policy, isGoal, 1.0)
      val (action, learned) = agent.agentFunction(StateReward("goal", 10.0), PassiveTDAgentState[String, String])
      (action must beNone) and (learned.u must_== Map("goal" -> 10.0)) and (learned.ns must beEmpty)
    }
    "move U(s) all the way to the target on the first update of a single step, with alpha(1) = 1" in {
      val state = oneStep.runTrial(new PassiveTDAgent[String, String](policy, isGoal, 1.0), PassiveTDAgentState[String, String], new Random(3L))
      state.u("s") must beCloseTo(9.0, 1e-9)
    }
    "learn the reward as the utility without discount" in {
      val state = oneStep.runTrials(new PassiveTDAgent[String, String](policy, isGoal, 0.0), PassiveTDAgentState[String, String], 5, new Random(4L))
      state.u("s") must beCloseTo(-1.0, 1e-9)
    }
  }

  "Direct utility estimation" should {
    "estimate nothing without trials" in {
      oneStep.runTrials(new PassiveDUEAgent[String, String](policy, isGoal, 1.0), PassiveDUEAgentState[String], 0, new Random(5L)).u must
        beEmpty
    }
    "give the reward-to-go of a single step" in {
      val state = oneStep.runTrials(new PassiveDUEAgent[String, String](policy, isGoal, 1.0), PassiveDUEAgentState[String], 1, new Random(6L))
      (state.u("s") must beCloseTo(9.0, 1e-9)) and (state.u("goal") must beCloseTo(10.0, 1e-9))
    }
  }

  "The Q-learning agent" should {
    val agent = new QLearningAgent[String, String](twoActions, isGoal, 1.0, ne = 0, rPlus = 2.0, random = new Random(7L))
    "end at once a trial that starts in a terminal state, with Q(goal, None) = R(goal)" in {
      val state = atTheGoal.runTrial(agent, QLearningAgentState[String, String], new Random(8L))
      (state.q must_== Map(("goal", Option.empty[String]) -> 10.0)) and (state.s must beNone)
    }
    "take the first of the actions of the same Q-value as the greedy one" in {
      agent.greedyAction(QLearningAgentState[String, String], "s") must beSome("left")
    }
  }

  "The SARSA agent" should {
    "take the first of the actions of the same Q-value as the greedy one" in {
      val agent = new SARSAAgent[String, String](twoActions, isGoal, 1.0, ne = 0, rPlus = 2.0, random = new Random(9L))
      agent.greedyAction(QLearningAgentState[String, String], "s") must beSome("left")
    }
  }

  "The exploratory ADP agent" should {
    val agent = new ExploratoryADPAgent[String, String](s => if (s == "s") List("go") else Nil, isGoal, 1.0, ne = 2, rPlus = 20.0)
    "end at once a trial that starts in a terminal state" in {
      agent.agentFunction(StateReward("goal", 10.0), ExploratoryADPAgentState[String, String])._1 must beNone
    }
    "choose the only action of a state" in {
      val state = oneStep.runTrials(agent, ExploratoryADPAgentState[String, String], 3, new Random(10L))
      agent.greedyAction(state, "s") must beSome("go")
    }
  }
}
