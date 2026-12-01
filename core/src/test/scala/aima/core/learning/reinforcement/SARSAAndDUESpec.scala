package aima.core.learning.reinforcement

import aima.core.learning.reinforcement.FourByThreeWorld.{Cell, Move}
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * @author Donato Meoli
 */
class SARSAAndDUESpec extends Specification {

  val world = FourByThreeWorld.environment

  val path: List[Cell] = List(Cell(1, 1), Cell(1, 2), Cell(1, 3), Cell(2, 3), Cell(3, 3))

  "The passive direct utility estimation agent following the optimal policy" should {
    val agent = new PassiveDUEAgent[Cell, Move](FourByThreeWorld.optimalPolicy, world.isTerminal, 1.0)
    val state = world.runTrials(agent, PassiveDUEAgentState[Cell], 500, new Random(1L))

    "learn the utilities of figure 17.3 within 0.05 after 500 trials" in {
      path.map(c => math.abs(state.u(c) - FourByThreeWorld.utilities(c))).max must beLessThan(0.05)
    }
    "give the terminal states their rewards and forget the history after each trial" in {
      (state.u.get(Cell(4, 3)) must beSome(1.0)) and (state.history must beEmpty)
    }
    "estimate the utility of a state as the average of its rewards-to-go" in {
      // a trial a -> b -> c with rewards 1, 2, 3 and discount 0.5, then a trial b -> c
      val chain = new PassiveDUEAgent[String, String](Map("a" -> "go", "b" -> "go"), _ == "c", 0.5)
      val percepts = List(("a", 1.0), ("b", 2.0), ("c", 3.0), ("b", 2.0), ("c", 3.0))
      val learned = percepts.foldLeft(PassiveDUEAgentState[String]) {
        case (s, (name, reward)) => chain.agentFunction(StateReward(name, reward), s)._2
      }
      (learned.u("a") must beCloseTo(1.0 + 0.5 * 2.0 + 0.25 * 3.0, 1e-12)) and
        (learned.u("b") must beCloseTo(2.0 + 0.5 * 3.0, 1e-12)) and (learned.u("c") must beCloseTo(3.0, 1e-12))
    }
  }

  "The SARSA agent" should {
    "update Q(s, a) toward r + gamma Q(s', a') on a chain of one action" in {
      // the state 0 with reward 0 leads to the terminal state 1 with reward 1
      val chain = new SARSAAgent[Int, String](s => if (s == 0) List("go") else Nil, _ == 1, 0.9, 1, 2.0, new Random(1L))
      val (first, afterFirst)  = chain.agentFunction(StateReward(0, 0.0), QLearningAgentState[Int, String])
      val (second, afterTrial) = chain.agentFunction(StateReward(1, 1.0), afterFirst)
      (first must beSome("go")) and (second must beNone) and
        (afterTrial.q((0, Some("go"))) must beCloseTo(0.9, 1e-12)) and (afterTrial.q((1, None)) must beCloseTo(1.0, 1e-12))
    }

    val agent = new SARSAAgent[Cell, Move](world.actions, world.isTerminal, 1.0, ne = 5, rPlus = 2.0, random = new Random(11L))
    val state = world.runTrials(agent, QLearningAgentState[Cell, Move], 200, new Random(12L))

    "learn Q-values in the range of aima-python's test after 200 trials" in {
      (state.q.getOrElse((Cell(1, 2), Some(Move.Up)), 0.0) must beGreaterThanOrEqualTo(-0.5)) and
        (state.q.getOrElse((Cell(2, 1), Some(Move.Down)), 0.0) must beLessThanOrEqualTo(0.5))
    }
    "learn a value above 0.5 for the best action next to the +1 terminal state" in {
      Move.all.map(m => state.q.getOrElse((Cell(3, 3), Some(m)), 0.0)).max must beGreaterThan(0.5)
    }
  }
}
