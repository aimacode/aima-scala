package aima.core.search.adversarial

import aima.core.search.problems.{TicTacToe, TicTacToeState, TwoPlayerGame}
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * @author Donato Meoli
 */
class PlayGameSpec extends Specification {
  import TwoPlayerGame.{Action, Player, State, impl}

  val ttt: TicTacToe = TicTacToe()

  // MIN's best reply in the game of figure 5.2: the move to the leaf of least utility for MAX
  val minPlayer: State => Action = state => impl.getActions(state).minBy(a => impl.getUtility(impl.result(state, a)).value)

  // a board with no empty square left
  val full: TicTacToeState =
    ttt.state('O', List((1, 1), (1, 2), (2, 3), (3, 1), (3, 3)), List((1, 3), (2, 1), (2, 2), (3, 2)))

  "the random player must choose a legal move, every legal move sooner or later, and none when there is none" in {
    val player = PlayGame.randomPlayer[Player, State, Action](impl, Action("noAction"), new Random(7L))
    val moves  = List.fill(60)(player(impl.initialState))
    (moves.toSet must_== Set(Action("B"), Action("C"), Action("D"))) and
      (PlayGame.randomPlayer[Char, TicTacToeState, (Int, Int)](ttt, (0, 0), new Random(7L))(full) must_== ((0, 0)))
  }

  "the game of figure 5.2 played by minimax for MAX and MIN must end with utility 3, as in aima-python" in {
    val maxPlayer = MinimaxDecision.minMaxDecision[Player, State, Action](impl, Action("noAction"))
    (PlayGame.playToEnd[Player, State, Action](impl, List(maxPlayer, minPlayer)) must_== State("E")) and
      (PlayGame.playGame[Player, State, Action](impl, List(maxPlayer, minPlayer)) must_== UtilityValue(3))
  }

  "X playing alpha-beta must never lose at tic-tac-toe against a random player" in {
    val alphaBeta = AlphaBetaSearch.alphaBetaSearch[Char, TicTacToeState, (Int, Int)](ttt, (0, 0))
    val outcomes = (1 to 5).toList.map { seed =>
      val random = PlayGame.randomPlayer[Char, TicTacToeState, (Int, Int)](ttt, (0, 0), new Random(seed.toLong))
      PlayGame.playGame[Char, TicTacToeState, (Int, Int)](ttt, List(alphaBeta, random)).value
    }
    outcomes.forall(_ >= 0.0) must beTrue
  }

  "two random players must play tic-tac-toe to a terminal state" in {
    val random = PlayGame.randomPlayer[Char, TicTacToeState, (Int, Int)](ttt, (0, 0), new Random(3L))
    val end    = PlayGame.playToEnd[Char, TicTacToeState, (Int, Int)](ttt, List(random, random))
    (ttt.isTerminalState(end) must beTrue) and
      (List(-1.0, 0.0, 1.0).contains(PlayGame.playGame[Char, TicTacToeState, (Int, Int)](ttt, List(random, random)).value) must beTrue)
  }
}
