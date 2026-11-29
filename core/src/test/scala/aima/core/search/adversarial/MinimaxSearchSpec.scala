package aima.core.search.adversarial

import aima.core.search.problems.TwoPlayerGame
import org.specs2.mutable.Specification

class MinimaxSearchSpec extends Specification {
  import TwoPlayerGame.{Action, State, Player, impl}
  import impl._
  "Utility value of E" should {
    "be 3" in {
      getUtility(State("E")) must beEqualTo(UtilityValue(3))
    }
  }

  "Utility value of I" should {
    "be 4" in {
      getUtility(State("I")) must beEqualTo(UtilityValue(4))
    }
  }
  "Utility value of K" should {
    "be 14" in {
      getUtility(State("K")) must beEqualTo(UtilityValue(14))
    }
  }

  "Initial State" should {
    "be A" in {
      initialState must beEqualTo(State("A"))
    }
  }

  "First player in the game" should {
    "be MAX" in {
      getPlayer(initialState) must beEqualTo(Player("MAX"))
    }
  }

  "State to move to from intial state" should {
    "be B" in {
      MinimaxDecision.minMaxDecision[Player, State, Action](
        impl,
        Action("noAction")
      )(initialState) must beEqualTo(Action("B"))
    }
  }

  /** A game whose result depends on the state: a counter that each player raises by 1 or 2,
    * and the player who brings it to 4 or more loses (utility for MAX).
    */
  object Counter extends Game[String, (Int, String), Int] {
    def initialState: (Int, String)                              = (0, "MAX")
    def getPlayer(state: (Int, String)): String                  = state._2
    def getActions(state: (Int, String)): List[Int]              = List(1, 2)
    def result(state: (Int, String), action: Int): (Int, String) =
      (state._1 + action, if (state._2 == "MAX") "MIN" else "MAX")
    def isTerminalState(state: (Int, String)): Boolean = state._1 >= 4
    def getUtility(state: (Int, String)): UtilityValue =
      UtilityValue(if (state._2 == "MAX") 1 else -1) // the player who just moved has lost
  }

  "In a game whose result depends on the state" should {
    "MAX raise 2 to 3, so that MIN must reach 4" in {
      MinimaxDecision.minMaxDecision[String, (Int, String), Int](Counter, 0)((2, "MAX")) must beEqualTo(1)
    }
    "MAX raise 1 to 3, a different move from a different state" in {
      MinimaxDecision.minMaxDecision[String, (Int, String), Int](Counter, 0)((1, "MAX")) must beEqualTo(2)
    }
  }
}
