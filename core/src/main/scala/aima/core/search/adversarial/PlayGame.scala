package aima.core.search.adversarial

import scala.annotation.tailrec
import scala.util.Random

/**
  * Playing a game, as aima-python's Game.play_game and random_player: a player is a function from the state to the
  * move it makes in it (as returned by [[MinimaxDecision.minMaxDecision]] or [[AlphaBetaSearch.alphaBetaSearch]]),
  * and the players move in turn, the first one in the initial state, until the game is over.
  *
  * @author Donato Meoli
  */
object PlayGame {

  type GamePlayer[STATE, ACTION] = STATE => ACTION

  /** A player that chooses a legal move at random, or noAction when there is none. */
  def randomPlayer[PLAYER, STATE, ACTION](
      game: Game[PLAYER, STATE, ACTION],
      noAction: ACTION,
      random: Random
  ): GamePlayer[STATE, ACTION] = { state =>
    game.getActions(state) match {
      case Nil     => noAction
      case actions => actions(random.nextInt(actions.size))
    }
  }

  /** The terminal state reached when the players move in turn from the initial state. */
  def playToEnd[PLAYER, STATE, ACTION](
      game: Game[PLAYER, STATE, ACTION],
      players: List[GamePlayer[STATE, ACTION]]
  ): STATE = {
    require(players.nonEmpty, "at least one player is needed")
    @tailrec def play(state: STATE, turn: Int): STATE =
      if (game.isTerminalState(state)) state
      else play(game.result(state, players(turn % players.size)(state)), turn + 1)
    play(game.initialState, 0)
  }

  /** Plays the game and returns the utility of its terminal state for the player to move in the initial state. */
  def playGame[PLAYER, STATE, ACTION](
      game: Game[PLAYER, STATE, ACTION],
      players: List[GamePlayer[STATE, ACTION]]
  ): UtilityValue =
    game.utility(playToEnd(game, players), game.getPlayer(game.initialState))
}
