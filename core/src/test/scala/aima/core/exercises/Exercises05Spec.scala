package aima.core.exercises

import aima.core.search.adversarial.AlphaBetaCutoffSearch.withEvaluation
import aima.core.search.adversarial.{Expectiminimax, Game, MinimaxDecision, PlayGame, StochasticGame, UtilityValue}
import aima.core.search.problems.{TicTacToe, TicTacToeState, TwoPlayerGame}
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises of chapter 5 (Adversarial Search) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises05Spec extends Specification {
  import Exercises05Spec._

  // 5-Adversarial-Search/ex_7
  "ch05_ex7: minimax decisions earn MAX at least the minimax value against any MIN policy" in {
    val random = new Random(7L)
    val figure = TwoPlayerGame.impl
    val figureValue = minimaxValue(figure, figure.initialState)
    val figureGames = List.fill(10) {
      val maxPlayer = MinimaxDecision.minMaxDecision(figure, TwoPlayerGame.Action("none"))
      val minPlayer = PlayGame.randomPlayer(figure, TwoPlayerGame.Action("none"), random)
      PlayGame.playGame(figure, List(maxPlayer, minPlayer)).value
    }
    figureValue must beEqualTo(3.0)
    figureGames.forall(_ >= figureValue) must beTrue

    // tic-tac-toe after X in a corner and O in the center, with X to move
    val ticTacToe = new FromState(TicTacToe(), TicTacToe().state('X', List((1, 1)), List((2, 2))))
    val value     = minimaxValue(ticTacToe, ticTacToe.initialState)
    val games = List.fill(5) {
      val maxPlayer = MinimaxDecision.minMaxDecision(ticTacToe, (0, 0))
      val minPlayer = PlayGame.randomPlayer(ticTacToe, (0, 0), random)
      PlayGame.playGame(ticTacToe, List(maxPlayer, minPlayer)).value
    }
    value must beEqualTo(0.0)
    games.forall(_ >= value) must beTrue
  }

  // 5-Adversarial-Search/ex_9
  "ch05_ex9: depth-2 alpha-beta with the X1/X2/O1/O2 evaluation chooses the move of depth-2 minimax" in {
    val game = TicTacToe()
    val positions = List(
      game.initialState,
      game.state('O', List((1, 1)), Nil),
      game.state('X', List((1, 1)), List((2, 2))),
      game.state('X', List((2, 2), (1, 3)), List((1, 1), (3, 1)))
    )
    positions.forall { position =>
      val player   = game.getPlayer(position)
      val cutoff   = (s: TicTacToeState, depth: Int) => depth >= 2 || game.isTerminalState(s)
      val evaluate = (s: TicTacToeState, p: Char) => UtilityValue(evaluation(game, s, p))
      val alphaBeta = withEvaluation(game, (0, 0), cutoff, evaluate)(position)
      val minimax = game.getActions(position).maxBy { a =>
        depthLimitedMinimax(game, game.result(position, a), 1, 2, player)
      }
      alphaBeta == minimax
    } must beTrue
    // on the empty board the center has the highest evaluation after O's best reply
    val twoPlies = (s: TicTacToeState, depth: Int) => depth >= 2 || game.isTerminalState(s)
    val evaluate = (s: TicTacToeState, p: Char) => UtilityValue(evaluation(game, s, p))
    withEvaluation(game, (0, 0), twoPlies, evaluate)(game.initialState) must beEqualTo((2, 2))
  }

  // 5-Adversarial-Search/ex_20
  "ch05_ex20: a positive linear transformation of the leaves leaves the expectiminimax move unchanged" in {
    val random = new Random(20L)
    List.fill(20) {
      val leaves = (for {
        move   <- List("a", "b", "c")
        chance <- List("L", "H")
        reply  <- List("x", "y")
      } yield (move + chance + reply) -> (random.nextInt(41) - 20).toDouble).toMap
      val p          = 0.1 + 0.8 * random.nextDouble()
      val (a, b)     = (0.5 + 3 * random.nextDouble(), random.nextInt(21) - 10.0)
      val original   = new RandomChanceGame(leaves, p)
      val transposed = new RandomChanceGame(leaves.map { case (k, v) => k -> (a * v + b) }, p)
      val before     = Expectiminimax.expectiminimaxValue(original, "")
      val after      = Expectiminimax.expectiminimaxValue(transposed, "")
      val values = List("a", "b", "c").map { m =>
        List("L" -> p, "H" -> (1 - p)).map { case (c, q) => q * math.min(leaves(m + c + "x"), leaves(m + c + "y")) }.sum
      }
      // with a unique best move, the decision must be the same; the value is transformed as the leaves
      (values.count(_ == values.max) > 1 ||
      Expectiminimax.expectiminimaxDecision(original, "")("") ==
        Expectiminimax.expectiminimaxDecision(transposed, "")("")) && math.abs(after - (a * before + b)) < 1e-9
    }.forall(identity) must beTrue
  }
}

object Exercises05Spec {

  /** A game that starts from a given state of another game. */
  final class FromState[P, S, A](game: Game[P, S, A], start: S) extends Game[P, S, A] {
    def initialState: S                                  = start
    def getPlayer(state: S): P                           = game.getPlayer(state)
    def getActions(state: S): List[A]                    = game.getActions(state)
    def result(state: S, action: A): S                   = game.result(state, action)
    def isTerminalState(state: S): Boolean               = game.isTerminalState(state)
    def getUtility(state: S): UtilityValue               = game.getUtility(state)
    override def utility(state: S, player: P): UtilityValue = game.utility(state, player)
  }

  /** The minimax value of a state for the player to move at the initial state of the game. */
  def minimaxValue[P, S, A](game: Game[P, S, A], state: S): Double = {
    val max = game.getPlayer(game.initialState)
    def value(s: S): Double =
      if (game.isTerminalState(s)) game.utility(s, max).value
      else {
        val values = game.getActions(s).map(a => value(game.result(s, a)))
        if (game.getPlayer(s) == max) values.max else values.min
      }
    value(state)
  }

  /** 3 X2 + X1 - (3 O2 + O1), with Xn the lines with n marks of the player and none of the opponent. */
  def evaluation(game: TicTacToe, state: TicTacToeState, player: Char): Double =
    if (game.isTerminalState(state)) 100.0 * game.utility(state, player).value
    else {
      val opponent = if (player == 'X') 'O' else 'X'
      val lines = (1 to 3).toList.map(x => (1 to 3).toList.map(y => (x, y))) ++
        (1 to 3).toList.map(y => (1 to 3).toList.map(x => (x, y))) ++
        List((1 to 3).toList.map(i => (i, i)), (1 to 3).toList.map(i => (i, 4 - i)))
      def count(mark: Char, other: Char, n: Int): Int =
        lines.count { line =>
          val marks = line.flatMap(state.board.get)
          marks.count(_ == mark) == n && !marks.contains(other)
        }
      (3 * count(player, opponent, 2) + count(player, opponent, 1) -
        (3 * count(opponent, player, 2) + count(opponent, player, 1))).toDouble
    }

  /** Minimax that evaluates the states at the given depth for the given player. */
  def depthLimitedMinimax(game: TicTacToe, state: TicTacToeState, depth: Int, limit: Int, player: Char): Double =
    if (depth >= limit || game.isTerminalState(state)) evaluation(game, state, player)
    else {
      val values = game.getActions(state).map(a => depthLimitedMinimax(game, game.result(state, a), depth + 1, limit, player))
      if (game.getPlayer(state) == player) values.max else values.min
    }

  /**
   * MAX moves a, b or c to a chance node, whose roll is L with probability p and H otherwise, then MIN moves x or
   * y to a leaf. The states are the moves made so far, e.g. "aLx".
   */
  final class RandomChanceGame(leaves: Map[String, Double], p: Double)
      extends StochasticGame[String, String, String, String] {
    def initialState: String             = ""
    def getPlayer(state: String): String = if (state.length == 2) "MIN" else "MAX"
    def getActions(state: String): List[String] = state.length match {
      case 0 => List("a", "b", "c")
      case 2 => List("x", "y")
      case _ => Nil
    }
    def result(state: String, action: String): String = state + action
    def isTerminalState(state: String): Boolean        = leaves.contains(state)
    def getUtility(state: String): UtilityValue        = UtilityValue(leaves.getOrElse(state, 0.0))
    override def utility(state: String, player: String): UtilityValue =
      UtilityValue(if (player == "MAX") getUtility(state).value else -getUtility(state).value)
    def chances(state: String): List[String]           = List("L", "H")
    def outcome(state: String, chance: String): String = state + chance
    def probability(chance: String): Double            = if (chance == "L") p else 1 - p
  }
}
