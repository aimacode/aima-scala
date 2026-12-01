package aima.core.learning.reinforcement

import aima.core.learning.reinforcement.FourByThreeWorld.{Cell, Move}
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class ReinforcementLearningSpec extends Specification {

  val world = FourByThreeWorld.environment

  // the states that the optimal policy visits often from (1, 1), whose utilities a passive agent learns best
  val path: List[Cell] = List(Cell(1, 1), Cell(1, 2), Cell(1, 3), Cell(2, 3), Cell(3, 3))

  def farthest(u: Map[Cell, Double]): Double =
    path.map(c => math.abs(u.getOrElse(c, 0.0) - FourByThreeWorld.utilities(c))).foldLeft(0.0)((a, b) => math.max(a, b))

  "The 4 x 3 world" should {
    "move as intended with probability 0.8, and bump into the wall otherwise from (1, 1) going up" in {
      world.transition(Cell(1, 1), Move.Up) must beEqualTo(List((Cell(1, 2), 0.8), (Cell(1, 1), 0.1), (Cell(2, 1), 0.1)))
    }
    "have no actions in the terminal states" in {
      world.actions(Cell(4, 3)) must beEmpty
    }
  }

  "The passive ADP agent following the optimal policy" should {
    val agent = new PassiveADPAgent[Cell, Move](FourByThreeWorld.optimalPolicy, world.isTerminal, 1.0)
    val state = world.runTrials(agent, PassiveADPAgentState[Cell, Move], 500, new Random(1L))

    "learn the utilities of figure 17.3 within 0.06 after 500 trials" in {
      farthest(state.u) must beCloseTo(0.0, 0.06)
    }
    "give the terminal states their rewards" in {
      state.u.get(Cell(4, 3)) must beSome(1.0)
    }
  }

  "The passive TD agent following the optimal policy" should {
    val agent = new PassiveTDAgent[Cell, Move](FourByThreeWorld.optimalPolicy, world.isTerminal, 1.0)
    val state = world.runTrials(agent, PassiveTDAgentState[Cell, Move], 2000, new Random(2L))

    "learn the utilities of figure 17.3 within 0.1 after 2000 trials" in {
      farthest(state.u) must beCloseTo(0.0, 0.1)
    }
  }

  "The Q-learning agent" should {
    val agent =
      new QLearningAgent[Cell, Move](world.actions, world.isTerminal, 1.0, ne = 100, rPlus = 2.0, random = new Random(3L))
    val state = world.runTrials(agent, QLearningAgentState[Cell, Move], 1000, new Random(4L))

    "learn to go up from (1, 1), the optimal first action of figure 17.2" in {
      agent.greedyAction(state, Cell(1, 1)) must beSome(Move.Up: Move)
    }
    "learn the utility of (1, 1), the best Q-value there, within 0.1" in {
      state.q.getOrElse((Cell(1, 1), Some(Move.Up)), 0.0) must beCloseTo(0.705, 0.1)
    }
  }

  "The exploratory ADP agent with R+ = 2 and Ne = 5" should {
    val agent = new ExploratoryADPAgent[Cell, Move](world.actions, world.isTerminal, 1.0, ne = 5, rPlus = 2.0)
    val state = world.runTrials(agent, ExploratoryADPAgentState[Cell, Move], 100, new Random(5L))

    "try every action of (1, 1) at least Ne times" in {
      Move.all.forall(m => state.nsa.getOrElse((Cell(1, 1), m), 0) >= 5) must beTrue
    }
    "learn to go up from (1, 1), the optimal first action of figure 17.2" in {
      agent.greedyAction(state, Cell(1, 1)) must beSome(Move.Up: Move)
    }
    "learn the utility of (1, 1) within 0.06 after 100 trials" in {
      state.u.getOrElse(Cell(1, 1), 0.0) must beCloseTo(0.705, 0.06)
    }
    "look as good as R+ for an action never tried" in {
      agent.f(0.3, 0) must_== 2.0
    }
  }
}
