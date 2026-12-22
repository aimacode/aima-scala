package aima.core.search.adversarial

import aima.core.search.problems.{TicTacToe, TicTacToeState}
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class MonteCarloTreeSearchSpec extends Specification {

  def mcts(seed: Long): ((Int, String)) => Int =
    MonteCarloTreeSearch.monteCarloTreeSearch[String, (Int, String), Int](CounterGame, 0, 500, new Random(seed))

  "In a game whose result depends on the state" should {
    "MAX raise 2 to 3, so that MIN must reach 4" in {
      mcts(1L)((2, "MAX")) must beEqualTo(1)
    }
    "MAX raise 1 to 3, a different move from a different state" in {
      mcts(2L)((1, "MAX")) must beEqualTo(2)
    }
  }

  "From a terminal state" should {
    "the search return no action" in {
      mcts(3L)((4, "MAX")) must beEqualTo(0)
    }
  }

  "In tic-tac-toe with O to move" should {
    "O take its only winning square, whose utility for O is 1" in {
      val game  = TicTacToe()
      val state = game.state('O', List((1, 1), (1, 3), (3, 1)), List((2, 2), (2, 3)))
      MonteCarloTreeSearch.monteCarloTreeSearch[Char, TicTacToeState, (Int, Int)](game, (0, 0), 2000, new Random(4L))(state) must beEqualTo((2, 1))
    }
  }
}
