package aima.core.learning.reinforcement

import aima.core.search.problems.TicTacToe
import org.specs2.mutable.Specification

import scala.util.Random

/**
  * @author Donato Meoli
  */
class TDSelfPlaySpec extends Specification {
  import TDSelfPlay._

  private val game = TicTacToe()

  "the tic-tac-toe features" should {
    "be 0 on the empty board" in {
      ticTacToeFeatures(game.initialState) must_== Vector.fill(8)(0.0)
    }
    "count the lines with one and two marks, and who holds the centre" in {
      ticTacToeFeatures(game.state('X', List((1, 1), (1, 2)), List((3, 3)))) must_==
        Vector(2.0, 2.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0)
      // the pairs of X count apart when O is to move
      ticTacToeFeatures(game.state('O', List((1, 1), (1, 2), (2, 2)), List((3, 3)))).drop(4) must_==
        Vector(0.0, 0.0, 2.0, 0.0)
    }
  }

  "the linear evaluation" should {
    "be the utility of a terminal state, and weights times features otherwise" in {
      val won = game.result(game.state('X', List((1, 1), (1, 2)), List((3, 3), (2, 2))), (1, 3))
      linearEvaluation(game, Vector.fill(8)(5.0), ticTacToeFeatures)(won) must_== 1.0
      val open = game.state('X', List((1, 1), (1, 2)), List((3, 3)))
      linearEvaluation(game, Vector(1.0, 0.0, 0.0, 0.0, 10.0, 0.0, 0.0, 0.0), ticTacToeFeatures)(open) must_== 12.0
    }
  }

  "a player on the linear evaluation" should {
    "take a winning move, looking one move or two replies ahead" in {
      val state = game.state('X', List((1, 1), (1, 2)), List((3, 3), (2, 2)))
      player(game, Vector.fill(8)(0.0), ticTacToeFeatures)(state) must_== ((1, 3))
      player(game, Vector.fill(8)(0.0), ticTacToeFeatures, 2)(state) must_== ((1, 3))
    }
  }

  "TD learning by self-play" should {
    "leave the weights alone with no games, and learn that a pair of the player to move wins" in {
      TDSelfPlay(game, ticTacToeFeatures, 0, 0.02, 0.1, new Random(1L), Some(Vector.fill(8)(1.0))) must_==
        Vector.fill(8)(1.0)
      val weights = TDSelfPlay(game, ticTacToeFeatures, 300, 0.02, 0.1, new Random(1L))
      weights(7) must beLessThan(-0.3)
      weights(4) must beGreaterThan(0.1)
    }
  }
}
