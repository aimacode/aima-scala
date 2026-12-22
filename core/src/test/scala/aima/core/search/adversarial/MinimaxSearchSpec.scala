package aima.core.search.adversarial

import aima.core.search.problems.{TicTacToe, TicTacToeState, TwoPlayerGame}
import org.specs2.mutable.Specification

/**
 * @author Aditya Lahiri
 * @author Donato Meoli
 */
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

  "In a game whose result depends on the state" should {
    "MAX raise 2 to 3, so that MIN must reach 4" in {
      MinimaxDecision.minMaxDecision[String, (Int, String), Int](CounterGame, 0)((2, "MAX")) must beEqualTo(1)
    }
    "MAX raise 1 to 3, a different move from a different state" in {
      MinimaxDecision.minMaxDecision[String, (Int, String), Int](CounterGame, 0)((1, "MAX")) must beEqualTo(2)
    }
  }

  "the decision at a terminal state" should {
    "be no action" in {
      MinimaxDecision.minMaxDecision(impl, Action("none"))(State("E")) must beEqualTo(Action("none"))
    }
  }

  "In tic-tac-toe with O to move" should {
    "O take its only winning square, whose utility for O is 1" in {
      val game  = TicTacToe()
      val state = game.state('O', List((1, 1), (1, 3), (3, 1)), List((2, 2), (2, 3)))
      MinimaxDecision.minMaxDecision[Char, TicTacToeState, (Int, Int)](game, (0, 0))(state) must beEqualTo((2, 1))
    }
  }
}
