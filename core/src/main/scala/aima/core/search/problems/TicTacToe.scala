package aima.core.search.problems

import aima.core.search.adversarial.{Game, UtilityValue}

/** A state of tic-tac-toe: the player to move ('X' or 'O'), the utility for X (1 if X has won, -1 if O has won,
  * 0 otherwise), the marks on the board by square (x, y), and the squares still empty.
  */
final case class TicTacToeState(
    toMove: Char,
    utility: Int,
    board: Map[(Int, Int), Char],
    moves: List[(Int, Int)]
)

/** Tic-tac-toe (section 5.1 of the 3rd and 4th edition) on an h &times; v board, where k marks in a row win; X, the
  * MAX player, moves first. As in aima-python's TicTacToe, a move is a square (x, y), with x from 1 to h and y from
  * 1 to v.
  *
  * @author Donato Meoli
  */
final case class TicTacToe(h: Int = 3, v: Int = 3, k: Int = 3) extends Game[Char, TicTacToeState, (Int, Int)] {

  val squares: List[(Int, Int)] = for {
    x <- (1 to h).toList
    y <- (1 to v).toList
  } yield (x, y)

  def initialState: TicTacToeState = TicTacToeState('X', 0, Map.empty, squares)

  /** The state with the marks of X and O on the given squares and the given player to move. */
  def state(toMove: Char, xs: List[(Int, Int)], os: List[(Int, Int)]): TicTacToeState = {
    val board = xs.map(_ -> 'X').toMap ++ os.map(_ -> 'O')
    TicTacToeState(toMove, 0, board, squares.filterNot(board.contains))
  }

  def getPlayer(state: TicTacToeState): Char = state.toMove

  def getActions(state: TicTacToeState): List[(Int, Int)] = state.moves

  /** The state after the player to move marks the square; a move to a square already marked has no effect. */
  def result(state: TicTacToeState, move: (Int, Int)): TicTacToeState =
    if (!state.moves.contains(move)) state
    else {
      val board = state.board.updated(move, state.toMove)
      TicTacToeState(
        if (state.toMove == 'X') 'O' else 'X',
        computeUtility(board, move, state.toMove),
        board,
        state.moves.filterNot(_ == move)
      )
    }

  def isTerminalState(state: TicTacToeState): Boolean = state.utility != 0 || state.moves.isEmpty

  def getUtility(state: TicTacToeState): UtilityValue = UtilityValue(state.utility.toDouble)

  override def utility(state: TicTacToeState, player: Char): UtilityValue =
    UtilityValue(if (player == 'X') state.utility.toDouble else -state.utility.toDouble)

  /** 1 if the move of X makes k in a row, -1 if the move of O does, 0 otherwise. */
  def computeUtility(board: Map[(Int, Int), Char], move: (Int, Int), player: Char): Int =
    if (List((0, 1), (1, 0), (1, -1), (1, 1)).exists(delta => kInRow(board, move, player, delta)))
      (if (player == 'X') 1 else -1)
    else 0

  /** Whether there are k marks of the player in a row through the move, in the direction delta. */
  def kInRow(board: Map[(Int, Int), Char], move: (Int, Int), player: Char, delta: (Int, Int)): Boolean = {
    def count(dx: Int, dy: Int): Int =
      Iterator.iterate(move)(square => (square._1 + dx, square._2 + dy)).takeWhile(board.get(_).contains(player)).size
    count(delta._1, delta._2) + count(-delta._1, -delta._2) - 1 >= k
  }
}
