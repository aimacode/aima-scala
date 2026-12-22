package aima.core.search.adversarial

import aima.core.search.problems.{TicTacToe, TicTacToeState, TwoPlayerGame}
import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class AlphaBetaSearchSpec extends Specification {
  import TwoPlayerGame.{Action, State, Player, impl}

  "In the game of figure 5.2" should {
    "MAX move to B, as with minimax" in {
      AlphaBetaSearch.alphaBetaSearch[Player, State, Action](impl, Action("noAction"))(impl.initialState) must
        beEqualTo(Action("B"))
    }
  }

  "In a game whose result depends on the state" should {
    "MAX raise 2 to 3, so that MIN must reach 4" in {
      AlphaBetaSearch.alphaBetaSearch[String, (Int, String), Int](CounterGame, 0)((2, "MAX")) must beEqualTo(1)
    }
    "MAX raise 1 to 3, a different move from a different state" in {
      AlphaBetaSearch.alphaBetaSearch[String, (Int, String), Int](CounterGame, 0)((1, "MAX")) must beEqualTo(2)
    }
    "alpha-beta choose the move of minimax from every state" in {
      val alphaBeta = AlphaBetaSearch.alphaBetaSearch[String, (Int, String), Int](CounterGame, 0)
      val minimax   = MinimaxDecision.minMaxDecision[String, (Int, String), Int](CounterGame, 0)
      val states    = for { counter <- 0 to 3; player <- List("MAX", "MIN") } yield (counter, player)
      states.map(alphaBeta) must beEqualTo(states.map(minimax))
    }
  }

  "In tic-tac-toe with O to move" should {
    "O take its only winning square, whose utility for O is 1" in {
      val game  = TicTacToe()
      val state = game.state('O', List((1, 1), (1, 3), (3, 1)), List((2, 2), (2, 3)))
      AlphaBetaSearch.alphaBetaSearch[Char, TicTacToeState, (Int, Int)](game, (0, 0))(state) must beEqualTo((2, 1))
    }
  }
}
