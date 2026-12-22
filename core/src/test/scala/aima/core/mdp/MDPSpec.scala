package aima.core.mdp

import aima.core.mdp.GridAction._
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class MDPSpec extends Specification {
  val world: FourByThreeWorld = FourByThreeWorld()

  // the optimal policy of figure 17.2 (3rd edition; 17.2 in the 4th edition) for R = -0.04
  val optimal: Map[(Int, Int), GridAction] = Map(
    (1, 1) -> Up,
    (1, 2) -> Up,
    (1, 3) -> Right,
    (2, 1) -> Left,
    (2, 3) -> Right,
    (3, 1) -> Left,
    (3, 2) -> Up,
    (3, 3) -> Right,
    (4, 1) -> Left
  )

  "The 4 x 3 world" should {
    "move as intended with probability 0.8" in {
      (world.transition((1, 1), Up).toMap must_== Map((1, 2) -> 0.8, (1, 1) -> 0.1, (2, 1) -> 0.1)) and
        (world.transition((3, 3), Right).toMap must_== Map((4, 3) -> 0.8, (3, 3) -> 0.1, (3, 2) -> 0.1)) and
        (world.actions((4, 3)) must beEmpty)
    }
    "reward -0.04 for each step, plus +1 or -1 for entering a terminal state" in {
      (world.reward((1, 1), Up, (1, 2)) must beCloseTo(-0.04 +/- 1e-12)) and
        (world.reward((3, 3), Right, (4, 3)) must beCloseTo(0.96 +/- 1e-12)) and
        (world.reward((3, 2), Right, (4, 2)) must beCloseTo(-1.04 +/- 1e-12)) and
        (world.states must haveSize(11)) and (world.initialState must_== ((1, 1)))
    }
  }

  "Policy-Evaluation" should {
    val zero = world.states.map(s => (s, 0.0)).toMap
    "make one Bellman update for the policy: U(3, 3) = 0.8 (1 - 0.04) - 0.2 (0.04) = 0.76" in {
      val u = PolicyIteration.policyEvaluation(optimal, zero, world, 1)
      (u((3, 3)) must beCloseTo(0.76 +/- 1e-12)) and (u((1, 1)) must beCloseTo(-0.04 +/- 1e-12)) and
        (u((4, 3)) must_== 0.0)
    }
    "converge to the utilities of figure 17.3 for the optimal policy" in {
      val u = PolicyIteration.policyEvaluation(optimal, zero, world, 1000)
      (u((1, 1)) must beCloseTo(0.705 +/- 0.001)) and (u((3, 3)) must beCloseTo(0.918 +/- 0.001)) and
        (u((4, 1)) must beCloseTo(0.388 +/- 0.001))
    }
  }

  "Value-Iteration" should {
    "give the utilities of figure 17.3 with gamma = 1" in {
      val u = ValueIteration(world, 1e-6)
      val expected = Map(
        (1, 1) -> 0.705,
        (1, 2) -> 0.762,
        (1, 3) -> 0.812,
        (2, 1) -> 0.655,
        (2, 3) -> 0.868,
        (3, 1) -> 0.611,
        (3, 2) -> 0.660,
        (3, 3) -> 0.918,
        (4, 1) -> 0.388
      )
      expected.forall { case (s, v) => math.abs(u(s) - v) < 0.001 } must beTrue
    }
    "lead to the optimal policy" in {
      MDP.bestPolicy(world, ValueIteration(world, 1e-6)) must_== optimal
    }
  }

  "The sequence of value iteration" should {
    "start from 0 and give each state its best expected reward after one step" in {
      val v = ValueIteration.sequence(world, 3)
      (v must haveSize(4)) and (v.head.values.forall(_ == 0.0) must beTrue) and
        // V_1(3, 3) = 0.8 (1 - 0.04) - 0.1 (0.04) - 0.1 (0.04), and -0.04 wherever no terminal state is near
        (v(1)((3, 3)) must beCloseTo(0.76 +/- 1e-12)) and (v(1)((1, 1)) must beCloseTo(-0.04 +/- 1e-12)) and
        (v(1)((4, 3)) must_== 0.0)
    }
    "make the second Bellman update V_2(3, 3) = 0.8 (0.96) + 0.1 (0.72) + 0.1 (-0.08) = 0.832" in {
      // moving Right, the agent stays in (3, 3), where V_1 = 0.76, or slips to (3, 2), where V_1 = -0.04
      ValueIteration.sequence(world, 2)(2)((3, 3)) must beCloseTo(0.832 +/- 1e-12)
    }
    "tend to the utilities of figure 17.3 with gamma = 1" in {
      val u = ValueIteration.sequence(world, 200).last
      val expected = Map(
        (1, 1) -> 0.705,
        (1, 2) -> 0.762,
        (1, 3) -> 0.812,
        (2, 1) -> 0.655,
        (2, 3) -> 0.868,
        (3, 1) -> 0.611,
        (3, 2) -> 0.660,
        (3, 3) -> 0.918,
        (4, 1) -> 0.388
      )
      (u((4, 3)) must_== 0.0) and (u((4, 2)) must_== 0.0) and
        (expected.forall { case (s, v) => math.round(u(s) * 1000) == math.round(v * 1000) } must beTrue)
    }
    "tend to the result of Value-Iteration with gamma = 0.9" in {
      val discounted = FourByThreeWorld(gamma = 0.9)
      val u          = ValueIteration(discounted, 1e-12)
      val last       = ValueIteration.sequence(discounted, 300).last
      discounted.states.forall(s => math.abs(last(s) - u(s)) < 1e-9) must beTrue
    }
    "start from the given estimates" in {
      val u0 = world.states.map(s => (s, 1.0)).toMap
      ValueIteration.sequence(world, 0, Some(u0)) must_== List(u0)
    }
  }

  "Policy-Iteration" should {
    "find the optimal policy from any random initial policy" in {
      List(13L, 14L, 15L).map(seed => PolicyIteration(world, new Random(seed))) must_== List.fill(3)(optimal)
    }
  }

  "POMDP-Value-Iteration" should {
    // the two-state world of section 17.4: Stay keeps the state and Go switches it with probability 0.9, the sensor
    // reports the right state with probability 0.6, and R(0) = 0, R(1) = 1
    def twoStates(gamma: Double): POMDP[Int, String, Int] =
      POMDP(
        List(0, 1),
        List("Stay", "Go"),
        List(0, 1),
        (s: Int, a: String) => if (a == "Stay") List((s, 0.9), (1 - s, 0.1)) else List((1 - s, 0.9), (s, 0.1)),
        (e: Int, s: Int) => if (e == s) 0.6 else 0.4,
        (s: Int) => s.toDouble,
        gamma
      )

    "give the one-step plans [Stay] and [Go] the utilities of the book" in {
      val pomdp = twoStates(1.0)
      val plans = POMDPValueIteration.nextPlans(pomdp, List(POMDPValueIteration.emptyPlan(pomdp)))
      val alphas = plans.map {
        case AlphaPlan(PlanStep(a, _), alpha) => (a, alpha.map(x => math.round(x * 10) / 10.0))
        case AlphaPlan(EmptyPlan(), alpha)    => ("", alpha)
      }
      alphas must_== List(("Stay", Vector(0.1, 1.9)), ("Go", Vector(0.9, 1.1)))
    }
    "converge to the utilities of the belief states with gamma = 0.9" in {
      val u = POMDPValueIteration(twoStates(0.9), 0.1, resolution = 20)
      // the belief states (P(0), P(1)) = (0, 1), (0.5, 0.5) and (1, 0)
      (POMDPValueIteration.utility(u, Vector(0.0, 1.0)) must beCloseTo(7.040 +/- 0.01)) and
        (POMDPValueIteration.utility(u, Vector(0.5, 0.5)) must beCloseTo(5.697 +/- 0.01)) and
        (POMDPValueIteration.utility(u, Vector(1.0, 0.0)) must beCloseTo(6.040 +/- 0.01))
    }
  }

  "the edge cases of the MDP solvers" should {
    // a state with one action that leads at once to a terminal state
    object oneStep extends MDP[String, String] {
      val states: List[String]                                   = List("s", "end")
      val initialState: String                                   = "s"
      val gamma: Double                                          = 0.9
      def actions(s: String): List[String]                       = if (s == "s") List("go") else Nil
      def transition(s: String, a: String): List[(String, Double)] = List(("end", 1.0))
      def reward(s: String, a: String, sPrime: String): Double   = 2.0
    }
    "give the terminal states utility 0 and the others their one reward" in {
      val u = ValueIteration(oneStep, 1e-9)
      u("end") must beEqualTo(0.0)
      u("s") must beCloseTo(2.0, 1e-9)
    }
    "choose the only action, and no action in a terminal state" in {
      PolicyIteration(oneStep, new Random(1L)) must beEqualTo(Map("s" -> "go"))
      MDP.bestPolicy(oneStep, Map("s" -> 0.0, "end" -> 0.0)) must beEqualTo(Map("s" -> "go"))
    }
    "evaluate an empty policy as 0 everywhere" in {
      PolicyIteration.policyEvaluation(Map.empty[String, String], Map("s" -> 0.0, "end" -> 0.0), oneStep, 5) must
        beEqualTo(Map("s" -> 0.0, "end" -> 0.0))
    }
  }
}
