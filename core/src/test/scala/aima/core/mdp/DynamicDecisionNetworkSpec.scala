package aima.core.mdp

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class DynamicDecisionNetworkSpec extends Specification {

  // two states; the actions 0 and 1 pay off in the states 0 and 1 and scramble the state, the action 2 keeps the
  // state and senses it through the sensor model [[0.8, 0.2], [0.3, 0.7]]
  val process: DecisionProcess[Int, Int, Int] = new DecisionProcess[Int, Int, Int](
    List(0, 1),
    List(0, 1, 2),
    List(0, 1),
    (s, a) => if (a == 2) List((s, 1.0)) else List((0, 0.65), (1, 0.35)),
    (e, s, a) =>
      if (a == 2) Vector(Vector(0.8, 0.2), Vector(0.3, 0.7))(s)(e)
      else 0.5,
    (s, a) => Vector(Vector(5.0, -10.0), Vector(-20.0, 5.0), Vector(-1.0, -1.0))(a)(s),
    0.95
  )

  "The belief update" should {
    "move the uniform belief towards state 0 after sensing percept 0" in {
      val b = DynamicDecisionNetwork.updateBelief(process, Map(0 -> 0.5, 1 -> 0.5), 2, 0)
      (b(0) must beCloseTo(0.8 / 1.1, 1e-9)) and (b(1) must beCloseTo(0.3 / 1.1, 1e-9))
    }
  }

  "The dynamic decision network look-ahead" should {
    "commit to the rewarding action when the state is almost known" in {
      (DynamicDecisionNetwork.lookahead(process, Map(0 -> 0.9, 1 -> 0.1), 1) must_== 0) and
        (DynamicDecisionNetwork.lookahead(process, Map(0 -> 0.1, 1 -> 0.9), 1) must_== 1)
    }
    "gather information first when the state is unknown" in {
      DynamicDecisionNetwork.lookahead(process, Map(0 -> 0.5, 1 -> 0.5), 2) must_== 2
    }
    "give the utility of the empty horizon as 0" in {
      DynamicDecisionNetwork.utility(process, Map(0 -> 0.5, 1 -> 0.5), 0) must_== 0.0
    }
    "read a look-ahead of depth 0 as depth 1, the action of the best immediate reward" in {
      // the book defines no look-ahead without a decision node; with the utility 0 below the horizon, depth 0 and
      // depth 1 rank the actions by their reward alone, which differs from the choice of depth 2 on the uniform belief
      val uniform = Map(0 -> 0.5, 1 -> 0.5)
      (DynamicDecisionNetwork.lookahead(process, Map(0 -> 0.9, 1 -> 0.1), 0) must_== 0) and
        (DynamicDecisionNetwork.lookahead(process, Map(0 -> 0.1, 1 -> 0.9), 0) must_== 1) and
        (DynamicDecisionNetwork.lookahead(process, uniform, 0) must_==
          DynamicDecisionNetwork.lookahead(process, uniform, 1))
    }
    "choose the only action of a process with a single action" in {
      val single = new DecisionProcess[Int, Int, Int](
        process.states,
        List(2),
        process.percepts,
        process.transition,
        process.sensor,
        process.reward,
        process.gamma
      )
      DynamicDecisionNetwork.lookahead(single, Map(0 -> 0.9, 1 -> 0.1), 2) must_== 2
    }
  }
}
