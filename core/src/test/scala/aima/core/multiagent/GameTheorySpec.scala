package aima.core.multiagent

import aima.core.multiagent.StrategicGames.Payoff
import aima.core.search.problems.TwoPlayerGame
import aima.core.search.problems.TwoPlayerGame.{Player, State}
import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class GameTheorySpec extends Specification {

  def matrix(rows: Vector[Int]*): Payoff = rows.toVector.map(_.map(_.toDouble))

  def close(a: Vector[Double], b: Vector[Double]): Boolean =
    a.size == b.size && a.zip(b).forall { case (x, y) => math.abs(x - y) < 1e-9 }

  // the prisoner's dilemma, with the utilities as minus the years in prison: 0 = testify, 1 = refuse,
  // indexed by the strategies of Ali (rows) and Bo (columns)
  val ali: Payoff = matrix(Vector(-5, 0), Vector(-10, -1))
  val bo: Payoff  = matrix(Vector(-5, -10), Vector(0, -1))

  val penniesRow: Payoff    = matrix(Vector(1, -1), Vector(-1, 1))
  val penniesColumn: Payoff = matrix(Vector(-1, 1), Vector(1, -1))

  "Dominance in the prisoner's dilemma" should {
    "make testify strongly dominate refuse for Ali" in {
      (StrategicGames.dominates(ali, 0, 1) must beTrue) and (StrategicGames.dominates(ali, 1, 0) must beFalse)
    }
    "make testify the dominant strategy of both players" in {
      (StrategicGames.dominantStrategy(ali) must beSome(0)) and
        (StrategicGames.dominantStrategy(bo.transpose) must beSome(0))
    }
    "find no dominant strategy in matching pennies" in {
      StrategicGames.dominantStrategy(penniesRow) must beNone
    }
    "tell weak from strong dominance" in {
      val weak = matrix(Vector(1, 1), Vector(1, 0))
      (StrategicGames.dominates(weak, 0, 1, strongly = false) must beTrue) and
        (StrategicGames.dominates(weak, 0, 1) must beFalse)
    }
  }

  "Iterated dominance" should {
    "reduce the prisoner's dilemma to (testify, testify)" in {
      StrategicGames.iteratedDominance(ali, bo) must_== ((List(0), List(0)))
    }
    "remove nothing from matching pennies" in {
      StrategicGames.iteratedDominance(penniesRow, penniesColumn) must_== ((List(0, 1), List(0, 1)))
    }
  }

  "The pure Nash equilibria" should {
    "be (testify, testify) alone in the prisoner's dilemma" in {
      StrategicGames.pureNashEquilibria(ali, bo) must_== List((0, 0))
    }
    "not exist in matching pennies" in {
      StrategicGames.pureNashEquilibria(penniesRow, penniesColumn) must beEmpty
    }
    "be the two matching outcomes of a coordination game" in {
      val coordination = matrix(Vector(2, 0), Vector(0, 1))
      StrategicGames.pureNashEquilibria(coordination, coordination) must_== List((0, 0), (1, 1))
    }
    "be the two matching outcomes of the battle of the sexes" in {
      StrategicGames.pureNashEquilibria(matrix(Vector(2, 0), Vector(0, 1)), matrix(Vector(1, 0), Vector(0, 2))) must_==
        List((0, 0), (1, 1))
    }
    "be hunting the stag together or foraging alone in the stag hunt" in {
      StrategicGames.pureNashEquilibria(matrix(Vector(3, 0), Vector(2, 2)), matrix(Vector(3, 2), Vector(0, 2))) must_==
        List((0, 0), (1, 1))
    }
  }

  "The mixed Nash equilibria" should {
    "be (testify, testify) alone in the prisoner's dilemma" in {
      StrategicGames.mixedNashEquilibria(ali, bo) must beLike {
        case List((x, y)) => (close(x, Vector(1.0, 0.0)) must beTrue) and (close(y, Vector(1.0, 0.0)) must beTrue)
      }
    }
    "be the maximin strategies [7/12, 5/12] of two-finger Morra played as a general-sum game" in {
      val morra = matrix(Vector(2, -3), Vector(-3, 4))
      StrategicGames.mixedNashEquilibria(morra, morra.map(_.map(-_))) must beLike {
        case List((x, y)) =>
          (close(x, Vector(7.0 / 12.0, 5.0 / 12.0)) must beTrue) and
            (close(y, Vector(7.0 / 12.0, 5.0 / 12.0)) must beTrue)
      }
    }
    "be the two pure equilibria and a mixed one, 2 y_0 = y_1 and 2 x_0 = x_1, in the coordination game" in {
      val coordination = matrix(Vector(2, 0), Vector(0, 1))
      val equilibria   = StrategicGames.mixedNashEquilibria(coordination, coordination)
      def row(i: Int, y: Vector[Double]): Double    = y.indices.map(j => coordination(i)(j) * y(j)).sum
      def column(j: Int, x: Vector[Double]): Double = x.indices.map(i => x(i) * coordination(i)(j)).sum
      // no pure deviation pays more than the equilibrium
      val stable = equilibria.forall {
        case (x, y) =>
          val value = x.indices.map(i => x(i) * row(i, y)).sum
          x.indices.forall(i => row(i, y) <= value + 1e-9) && y.indices.forall(j => column(j, x) <= value + 1e-9)
      }
      (equilibria.take(2) must_== List((Vector(1.0, 0.0), Vector(1.0, 0.0)), (Vector(0.0, 1.0), Vector(0.0, 1.0)))) and
        (equilibria must haveSize(3)) and
        (close(equilibria(2)._1, Vector(1.0 / 3.0, 2.0 / 3.0)) must beTrue) and
        (close(equilibria(2)._2, Vector(1.0 / 3.0, 2.0 / 3.0)) must beTrue) and (stable must beTrue)
    }
  }

  "A zero-sum game" should {
    "have value -1/12 and strategies [7/12, 5/12] in two-finger Morra" in {
      val solution = StrategicGames.solveZeroSumGame(matrix(Vector(2, -3), Vector(-3, 4)))
      (solution.value must beCloseTo(-1.0 / 12.0, 1e-9)) and
        (close(solution.rowStrategy, Vector(7.0 / 12.0, 5.0 / 12.0)) must beTrue) and
        (close(solution.columnStrategy, Vector(7.0 / 12.0, 5.0 / 12.0)) must beTrue)
    }
    "have value 0 and uniform strategies in matching pennies" in {
      val solution = StrategicGames.solveZeroSumGame(penniesRow)
      (solution.value must beCloseTo(0.0, 1e-9)) and
        (close(solution.rowStrategy, Vector(0.5, 0.5)) must beTrue) and
        (close(solution.columnStrategy, Vector(0.5, 0.5)) must beTrue)
    }
    "have the strategies 1/9, 1/9, 1/9, 1/3, 1/3 in rock-paper-scissors-fire-water" in {
      val payoff = matrix(
        Vector(0, -1, 1, -1, 1),
        Vector(1, 0, -1, -1, 1),
        Vector(-1, 1, 0, -1, 1),
        Vector(1, 1, 1, 0, -1),
        Vector(-1, -1, -1, 1, 0)
      )
      val solution = StrategicGames.solveZeroSumGame(payoff)
      val expected = Vector(1.0 / 9.0, 1.0 / 9.0, 1.0 / 9.0, 1.0 / 3.0, 1.0 / 3.0)
      (solution.value must beCloseTo(0.0, 1e-9)) and
        (close(solution.rowStrategy, expected) must beTrue) and
        (close(solution.columnStrategy, expected) must beTrue)
    }
    "be solved in pure strategies at a saddle point" in {
      val solution = StrategicGames.solveZeroSumGame(matrix(Vector(4, 3), Vector(2, 1)))
      (solution.value must beCloseTo(3.0, 1e-9)) and
        (close(solution.rowStrategy, Vector(1.0, 0.0)) must beTrue) and
        (close(solution.columnStrategy, Vector(0.0, 1.0)) must beTrue)
    }
  }

  "Backward induction" should {
    // the game tree of figure 5.2, MAX being player 0 and MIN player 1, the actions named after the states they reach
    def asTree(state: State): GameTree[String] = {
      val game = TwoPlayerGame.impl
      if (game.isTerminalState(state))
        Leaf(Vector(game.utility(state, Player("MAX")).value, game.utility(state, Player("MIN")).value))
      else
        Decision(
          if (game.getPlayer(state) == Player("MAX")) 0 else 1,
          game.getActions(state).map(a => (a.name, asTree(game.result(state, a))))
        )
    }

    "be minimax on the zero-sum game of figure 5.2: MAX plays a1 for 3, MIN answers b1, c1 and d3" in {
      BackwardInduction(asTree(TwoPlayerGame.impl.initialState)) must_==
        ((Vector(3.0, -3.0), Map(List.empty[String] -> "B", List("B") -> "E", List("C") -> "H", List("D") -> "M")))
    }
    "make both players testify in the prisoner's dilemma played in turn, Ali first" in {
      def outcome(ali: Int, bo: Int): GameTree[String] = Leaf(Vector(ali.toDouble, bo.toDouble))
      val tree = Decision(
        0,
        List(
          "testify" -> Decision(1, List("testify" -> outcome(-5, -5), "refuse" -> outcome(0, -10))),
          "refuse"  -> Decision(1, List("testify" -> outcome(-10, 0), "refuse" -> outcome(-1, -1)))
        )
      )
      BackwardInduction(tree) must_==
        ((
          Vector(-5.0, -5.0),
          Map(List.empty[String] -> "testify", List("testify") -> "testify", List("refuse") -> "testify")
        ))
    }
    "solve a leaf as itself" in {
      BackwardInduction[String](Leaf(Vector(1.0, 2.0))) must_== ((Vector(1.0, 2.0), Map.empty[List[String], String]))
    }
  }

  "The simplex method" should {
    "solve max 3x + 5y subject to x <= 4, 2y <= 12, 3x + 2y <= 18" in {
      val lp = LinearProgram.maximize(
        Vector(3.0, 5.0),
        Vector(Vector(1.0, 0.0), Vector(0.0, 2.0), Vector(3.0, 2.0)),
        Vector(4.0, 12.0, 18.0)
      )
      (lp.value must beCloseTo(36.0, 1e-9)) and (close(lp.x, Vector(2.0, 6.0)) must beTrue) and
        (close(lp.dual, Vector(0.0, 1.5, 1.0)) must beTrue)
    }
  }

  "the edge cases of game theory" should {
    val single: Payoff = Vector(Vector(3.0))
    "solve a game of one strategy each" in {
      StrategicGames.pureNashEquilibria(single, single) must beEqualTo(List((0, 0)))
      StrategicGames.dominantStrategy(single) must beSome(0)
      StrategicGames.iteratedDominance(single, single) must beEqualTo((List(0), List(0)))
      StrategicGames.solveZeroSumGame(single).value must beCloseTo(3.0, 1e-9)
    }
    "find no strictly dominant strategy between two equal ones, but find ties as equilibria" in {
      val tied: Payoff = Vector(Vector(1.0, 1.0), Vector(1.0, 1.0))
      StrategicGames.dominantStrategy(tied) must beNone
      StrategicGames.pureNashEquilibria(tied, tied).size must beEqualTo(4)
    }
    "eliminate neither of two equal strategies, even by weak dominance" in {
      val tied: Payoff = Vector(Vector(1.0, 1.0), Vector(1.0, 1.0))
      StrategicGames.iteratedDominance(tied, tied, strongly = false) must beEqualTo((List(0, 1), List(0, 1)))
    }
    "give a constant zero-sum game its constant as value, with mixed strategies that sum to 1" in {
      val solution = StrategicGames.solveZeroSumGame(Vector(Vector(2.0, 2.0), Vector(2.0, 2.0)))
      solution.value must beCloseTo(2.0, 1e-9)
      solution.rowStrategy.sum must beCloseTo(1.0, 1e-9)
      solution.columnStrategy.sum must beCloseTo(1.0, 1e-9)
    }
  }
}
