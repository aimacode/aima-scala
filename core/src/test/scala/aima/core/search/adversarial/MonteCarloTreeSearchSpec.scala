package aima.core.search.adversarial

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
}
