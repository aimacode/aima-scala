package aima.core.search.adversarial

import aima.core.search.problems.{TicTacToe, TicTacToeState, TwoPlayerGame}
import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class AlphaBetaCutoffSearchSpec extends Specification {
  import TwoPlayerGame.{Action, State, Player, impl}

  val ttt: TicTacToe = TicTacToe()

  /** The states of aima-python's tests of tic-tac-toe, with the best move of each one. */
  val tttStates = List(
    ttt.state('X', List((1, 1), (3, 3)), List((1, 2), (3, 2)))         -> ((2, 2)),
    ttt.state('O', List((1, 1), (3, 1), (3, 3)), List((1, 2), (3, 2))) -> ((2, 2)),
    ttt.state('O', List((1, 1)), Nil)                                  -> ((2, 2)),
    ttt.state('X', List((1, 1)), List((2, 2), (3, 1)))                 -> ((1, 3))
  )

  val fig52Moves = List("A" -> "B", "B" -> "E", "C" -> "H", "D" -> "M")

  "alpha-beta search with a cutoff" should {
    "choose the minimax move of each player in the game of figure 5.2" in {
      val search = AlphaBetaCutoffSearch.alphaBetaCutoffSearch[Player, State, Action](impl, Action("noAction"), 4)
      fig52Moves.map(m => search(State(m._1))) must beEqualTo(fig52Moves.map(m => Action(m._2)))
    }
    "choose the best move of X or O in tic-tac-toe" in {
      val search = AlphaBetaCutoffSearch.alphaBetaCutoffSearch(ttt, (0, 0), 9)
      tttStates.map(s => search(s._1)) must beEqualTo(tttStates.map(_._2))
    }
    "fall back on the evaluation function at the cutoff" in {
      // cut off below the moves of the root, with an evaluation that prefers the marks in the leftmost columns, X
      // takes the first square of column 1
      val prefersLeft: AlphaBetaCutoffSearch.EvaluationFunction[Char, TicTacToeState] =
        (s, player) => UtilityValue(s.board.collect { case ((x, _), mark) if mark == player => 4.0 - x }.sum)
      val cutoff = AlphaBetaCutoffSearch.depthCutoff(ttt, 0)
      AlphaBetaCutoffSearch.withEvaluation(ttt, (0, 0), cutoff, prefersLeft)(ttt.initialState) must beEqualTo((1, 1))
    }
  }

  "iterative-deepening alpha-beta search" should {
    val eval = AlphaBetaCutoffSearch.utilityEvaluation(ttt)
    "agree with the full search, deep enough, in the game of figure 5.2" in {
      val search = IterativeDeepeningAlphaBetaSearch.iterativeDeepeningAlphaBetaSearch[Player, State, Action](
        impl,
        Action("noAction"),
        3,
        AlphaBetaCutoffSearch.utilityEvaluation(impl)
      )
      fig52Moves.map(m => search(State(m._1))) must beEqualTo(fig52Moves.map(m => Action(m._2)))
    }
    "find the winning move of tic-tac-toe" in {
      val (state, move) = tttStates.head
      IterativeDeepeningAlphaBetaSearch.iterativeDeepeningAlphaBetaSearch(ttt, (0, 0), 9, eval)(state) must
        beEqualTo(move)
    }
    "return the move of the depth-1 search when no time is left" in {
      val (state, _) = tttStates.head
      val move = IterativeDeepeningAlphaBetaSearch.iterativeDeepeningAlphaBetaSearch(ttt, (0, 0), 9, eval, () => false)(
        state
      )
      ttt.getActions(state) must contain(move)
    }
  }
}
