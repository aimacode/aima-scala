package aima.core.learning.reinforcement

import aima.core.search.adversarial.{AlphaBetaCutoffSearch, Game, UtilityValue}
import aima.core.search.problems.TicTacToeState

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
  * The learning of a linear evaluation function by self-play (exercise 21.9 of the 3rd edition): two reinforcement
  * learning agents share one evaluation U(s) = &theta; &middot; f(s), from the point of view of the first player,
  * and play each other; after every move the weights take the generalized TD step of equation 21.13 (with
  * &gamma; = 1) towards the evaluation of the next state,
  * &theta;<sub>i</sub> &larr; &theta;<sub>i</sub> + &alpha; (R + U(s') - U(s)) &part;U(s)/&part;&theta;<sub>i</sub>,
  * where the game gives a reward only when it ends, the utility of the final state, which is then the value of s'.
  * Each agent moves greedily on the current evaluation, or at random with probability epsilon.
  *
  * @author Donato Meoli
  */
object TDSelfPlay {

  /** The utility of the state for the first player: the true one in a terminal state, weights &middot; features
    * otherwise.
    */
  def linearEvaluation[P, S, A](game: Game[P, S, A], weights: Vector[Double], features: S => Vector[Double])(state: S): Double =
    if (game.isTerminalState(state)) game.utility(state, game.getPlayer(game.initialState)).value
    else weights.zip(features(state)).map { case (w, f) => w * f }.sum

  /** A player that chooses its move by alpha-beta search cut off after depth replies (with depth 0 it looks one move
    * ahead), with the linear evaluation from the point of view of the player to move.
    */
  def player[P, S, A](game: Game[P, S, A], weights: Vector[Double], features: S => Vector[Double], depth: Int = 0)(
      state: S
  ): A = {
    val first = game.getPlayer(game.initialState)
    def evaluate(s: S, p: P): Double =
      (if (p == first) 1.0 else -1.0) * linearEvaluation(game, weights, features)(s)
    if (depth == 0) game.getActions(state).maxBy(a => evaluate(game.result(state, a), game.getPlayer(state)))
    else {
      val search = AlphaBetaCutoffSearch.withEvaluation[P, S, A](
        game,
        game.getActions(state).head,
        AlphaBetaCutoffSearch.depthCutoff(game, depth),
        (s, p) => UtilityValue(evaluate(s, p))
      )
      search(state)
    }
  }

  /** The weights after the given number of games of self-play, starting from the given weights (0 by default). */
  def apply[P, S, A](
      game: Game[P, S, A],
      features: S => Vector[Double],
      episodes: Int,
      alpha: Double,
      epsilon: Double,
      random: Random,
      initial: Option[Vector[Double]] = None
  ): Vector[Double] = {
    val start = initial.getOrElse(Vector.fill(features(game.initialState).size)(0.0))
    (1 to episodes).foldLeft(start) { (weights, _) =>
      Iterator
        .iterate((game.initialState, weights)) {
          case (state, w) =>
            val moves = game.getActions(state)
            val move =
              if (random.nextDouble() < epsilon) moves(random.nextInt(moves.size))
              else player(game, w, features)(state)
            val successor = game.result(state, move)
            val delta = linearEvaluation(game, w, features)(successor) - linearEvaluation(game, w, features)(state)
            (successor, w.zip(features(state)).map { case (wi, fi) => wi + alpha * delta * fi })
        }
        .dropWhile { case (state, _) => !game.isTerminalState(state) }
        .next()
        ._2
    }
  }

  /** Features of a tic-tac-toe state for an evaluation from the point of view of X: the number of lines with one X
    * and no O, and with one O and no X; who holds the centre; and the number of lines with two X and no O, and with
    * two O and no X, counted apart when X and when O is to move (a pair of the player to move wins at once).
    */
  def ticTacToeFeatures(state: TicTacToeState): Vector[Double] = {
    val lines =
      (1 to 3).map(y => (1 to 3).map(x => (x, y))) ++ (1 to 3).map(x => (1 to 3).map(y => (x, y))) ++
        List((1 to 3).map(i => (i, i)), (1 to 3).map(i => (i, 4 - i)))
    val turn = if (state.toMove == 'X') 0 else 2
    val f    = Array.fill(8)(0.0)
    lines.foreach { line =>
      val marks = line.map(state.board.get)
      (marks.count(_.contains('X')), marks.count(_.contains('O'))) match {
        case (1, 0) => f(0) += 1.0
        case (0, 1) => f(1) += 1.0
        case (2, 0) => f(4 + turn) += 1.0
        case (0, 2) => f(5 + turn) += 1.0
        case _      => ()
      }
    }
    f(2) = if (state.board.get((2, 2)).contains('X')) 1.0 else 0.0
    f(3) = if (state.board.get((2, 2)).contains('O')) 1.0 else 0.0
    f.toVector
  }
}
