package aima.core.search.adversarial

import aima.core.search.problems.TicTacToe
import org.specs2.mutable.Specification

import scala.util.Random

/** A game of one move: MAX chooses one of the leaves, whose utilities are given, and the leaves are terminal; without
  * leaves the root itself is terminal, with utility 0. The leaves are also the chance nodes, with no chance.
  *
  * @author Donato Meoli
  */
final class OneMoveGame(leaves: List[(String, Double)]) extends StochasticGame[String, String, String, String] {
  def initialState: String                          = "root"
  def getPlayer(state: String): String              = "MAX"
  def getActions(state: String): List[String]       = if (state == "root") leaves.map(_._1) else Nil
  def result(state: String, action: String): String = action
  def isTerminalState(state: String): Boolean       = state != "root" || leaves.isEmpty
  def getUtility(state: String): UtilityValue       = UtilityValue(leaves.toMap.getOrElse(state, 0.0))

  def chances(state: String): List[String]           = Nil
  def outcome(state: String, chance: String): String = state
  def probability(chance: String): Double            = 0.0
}

/** A game where MAX chooses a or b, and a roll gives outcome 1 with probability 1 and outcome 0 with probability 0. */
object CertainRollGame extends StochasticGame[String, String, String, String] {
  val leaves: Map[String, Double] = Map("a1" -> 1.0, "a0" -> 100.0, "b1" -> 2.0, "b0" -> -100.0)

  def initialState: String                          = "root"
  def getPlayer(state: String): String              = "MAX"
  def getActions(state: String): List[String]       = if (state == "root") List("a", "b") else Nil
  def result(state: String, action: String): String = action
  def isTerminalState(state: String): Boolean       = leaves.contains(state)
  def getUtility(state: String): UtilityValue       = UtilityValue(leaves.getOrElse(state, 0.0))

  def chances(state: String): List[String]           = List("1", "0")
  def outcome(state: String, chance: String): String = state + chance
  def probability(chance: String): Double            = if (chance == "1") 1.0 else 0.0
}

/** The edge cases of adversarial search: a terminal state, a single move, ties between moves, chance outcomes of
  * probability 0 and 1, no iterations of Monte Carlo tree search, and tic-tac-toe on a board of one square.
  */
class AdversarialEdgeCasesSpec extends Specification {
  val single   = new OneMoveGame(List("a" -> 1.0))
  val tied     = new OneMoveGame(List("a" -> 1.0, "b" -> 1.0))
  val terminal = new OneMoveGame(Nil)

  // every decision procedure, from the root of a game
  def decisions(g: OneMoveGame): List[String] = List(
    MinimaxDecision.minMaxDecision(g, "none")(g.initialState),
    AlphaBetaSearch.alphaBetaSearch(g, "none")(g.initialState),
    AlphaBetaCutoffSearch.alphaBetaCutoffSearch(g, "none", 2)(g.initialState),
    IterativeDeepeningAlphaBetaSearch
      .iterativeDeepeningAlphaBetaSearch(g, "none", 3, AlphaBetaCutoffSearch.utilityEvaluation(g))(g.initialState),
    Expectiminimax.expectiminimaxDecision(g, "none")(g.initialState),
    MonteCarloTreeSearch.monteCarloTreeSearch(g, "none", 20, new Random(1L))(g.initialState)
  )

  "The decision procedures" should {
    "choose the only move" in {
      decisions(single).distinct must_== List("a")
    }
    "choose the first of two moves of the same value" in {
      decisions(tied).distinct must_== List("a")
    }
    "return no action at a terminal state" in {
      decisions(terminal).distinct must_== List("none")
    }
  }

  "Expectiminimax" should {
    "value a terminal state by its utility" in {
      Expectiminimax.expectiminimaxValue(terminal, terminal.initialState) must beCloseTo(0.0, 1e-12)
    }
    "value a terminal state of a stochastic game by its utility" in {
      Expectiminimax.expectiminimaxValue(CertainRollGame, "b1") must beCloseTo(2.0, 1e-12)
    }
    "ignore the outcomes of probability 0" in {
      (Expectiminimax.expectiminimaxDecision(CertainRollGame, "none")("root") must_== "b") and
        (Expectiminimax.expectiminimaxValue(CertainRollGame, "root") must beCloseTo(2.0, 1e-12))
    }
  }

  "Monte Carlo tree search without iterations" should {
    "return the first legal move, since no move has a playout" in {
      MonteCarloTreeSearch.monteCarloTreeSearch(tied, "none", 0, new Random(2L))(tied.initialState) must_== "a"
    }
  }

  "Playing a game" should {
    "let the random player choose the only move" in {
      PlayGame.randomPlayer(single, "none", new Random(3L))(single.initialState) must_== "a"
    }
    "end at once, with the utility of the initial state, when it is terminal" in {
      (PlayGame.playToEnd(terminal, List(PlayGame.randomPlayer(terminal, "none", new Random(4L)))) must_== "root") and
        (PlayGame.playGame(terminal, List(PlayGame.randomPlayer(terminal, "none", new Random(5L)))) must_==
          UtilityValue(0.0))
    }
    "end after the only move of a game of a single move" in {
      PlayGame.playGame(single, List(PlayGame.randomPlayer(single, "none", new Random(6L)))) must_== UtilityValue(1.0)
    }
  }

  "Tic-tac-toe on a board of one square" should {
    "be won by X with its only move when one mark in a row wins" in {
      val game = TicTacToe(1, 1, 1)
      val move = AlphaBetaSearch.alphaBetaSearch(game, (0, 0))(game.initialState)
      val end  = game.result(game.initialState, move)
      (move must_== ((1, 1))) and (game.isTerminalState(end) must beTrue) and (game.getUtility(end) must_==
        UtilityValue(1.0))
    }
    "end in a tie when two marks in a row are needed" in {
      val game = TicTacToe(1, 1, 2)
      PlayGame.playGame(game, List(PlayGame.randomPlayer(game, (0, 0), new Random(7L)))) must_== UtilityValue(0.0)
    }
  }
}
