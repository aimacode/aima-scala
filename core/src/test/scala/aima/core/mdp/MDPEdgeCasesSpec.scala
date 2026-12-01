package aima.core.mdp

import org.specs2.mutable.Specification

import scala.util.Random

/** The edge cases of the MDP solvers: rewards of 0, an invalid discount, ties between actions, no Bellman updates,
  * terminal states, and POMDPs with a single state or a perfect sensor.
  *
  * @author Donato Meoli
  */
class MDPEdgeCasesSpec extends Specification {

  // a state with two actions of the same effect, which lead at once to a terminal state
  object twin extends MDP[String, String] {
    val states: List[String]                                     = List("s", "end")
    val initialState: String                                     = "s"
    val gamma: Double                                            = 0.9
    def actions(s: String): List[String]                         = if (s == "s") List("a", "b") else Nil
    def transition(s: String, a: String): List[(String, Double)] = List(("end", 1.0))
    def reward(s: String, a: String, sPrime: String): Double     = 1.0
  }

  "The 4 x 3 world with rewards of 0" should {
    val world = FourByThreeWorld(stepReward = 0.0, gamma = 0.9)
    "keep the squares of reward 0 as states, and value them by the terminal they lead to" in {
      val u = ValueIteration(world, 1e-6)
      (u.keySet must_== world.states.toSet) and (u((3, 3)) must beGreaterThan(0.0)) and
        (world.reward((1, 1), GridAction.Up, (1, 2)) must_== 0.0)
    }
    "have no actions in its terminal states" in {
      (world.actions((4, 3)) must beEmpty) and (world.isTerminal((4, 2)) must beTrue)
    }
  }

  "The MDP solvers" should {
    "reject a discount factor outside [0, 1]" in {
      (ValueIteration(FourByThreeWorld(gamma = 1.5), 0.001) must throwA[IllegalArgumentException]) and
        (PolicyIteration(FourByThreeWorld(gamma = -0.1), new Random(1L)) must throwA[IllegalArgumentException])
    }
    "keep the initial policy when two actions have the same value" in {
      (1L to 5L).forall { seed =>
        PolicyIteration(twin, new Random(seed))("s") == List("a", "b")(new Random(seed).nextInt(2))
      } must beTrue
    }
  }

  "Policy evaluation" should {
    "leave the utilities as they are with no Bellman updates" in {
      val u = Map("s" -> 5.0, "end" -> 3.0)
      PolicyIteration.policyEvaluation(Map("s" -> "a"), u, twin, 0) must_== u
    }
    "give the terminal states utility 0, and the others their reward" in {
      val u = PolicyIteration.policyEvaluation(Map("s" -> "a"), Map("s" -> 0.0, "end" -> 0.0), twin, 3)
      (u("end") must_== 0.0) and (u("s") must beCloseTo(1.0, 1e-12))
    }
  }

  "POMDP value iteration" should {
    "give a POMDP of one state and one action the utility R / (1 - gamma)" in {
      val one = POMDP[Int, String, Int](
        List(0),
        List("Stay"),
        List(0),
        (_: Int, _: String) => List((0, 1.0)),
        (_: Int, _: Int) => 1.0,
        (_: Int) => 1.0,
        0.5
      )
      POMDPValueIteration.utility(POMDPValueIteration(one, 0.01), Vector(1.0)) must beCloseTo(2.0, 0.05)
    }
    "give the corners of the belief simplex the utilities of the MDP when the sensor is perfect" in {
      // the two-state world of section 17.4 with a perfect sensor: the MDP utilities are U(0) = 8.1 and U(1) = 9.1
      val perfect = POMDP[Int, String, Int](
        List(0, 1),
        List("Stay", "Go"),
        List(0, 1),
        (s: Int, a: String) => if (a == "Stay") List((s, 0.9), (1 - s, 0.1)) else List((1 - s, 0.9), (s, 0.1)),
        (e: Int, s: Int) => if (e == s) 1.0 else 0.0,
        (s: Int) => s.toDouble,
        0.9
      )
      val u = POMDPValueIteration(perfect, 0.1, resolution = 10)
      (POMDPValueIteration.utility(u, Vector(1.0, 0.0)) must beCloseTo(8.1, 0.15)) and
        (POMDPValueIteration.utility(u, Vector(0.0, 1.0)) must beCloseTo(9.1, 0.15))
    }
  }
}
