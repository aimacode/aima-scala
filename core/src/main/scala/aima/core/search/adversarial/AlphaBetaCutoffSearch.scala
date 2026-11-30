package aima.core.search.adversarial

import scala.annotation.tailrec

/**
  * <pre>
  * H-MINIMAX(s, d) =
  *   EVAL(s, MAX)                                            if IS-CUTOFF(s, d)
  *   max<sub>a &isin; ACTIONS(s)</sub> H-MINIMAX(RESULT(s, a), d + 1)  if TO-MOVE(s) = MAX
  *   min<sub>a &isin; ACTIONS(s)</sub> H-MINIMAX(RESULT(s, a), d + 1)  if TO-MOVE(s) = MIN
  * </pre>
  *
  * Alpha-beta search with a cutoff test and an evaluation function in place of the terminal test and the utility
  * (section 5.4 of the 3rd edition, "Imperfect real-time decisions"; 5.3 in the 4th edition), as aima-python's
  * alpha_beta_cutoff_search: MAX-VALUE and MIN-VALUE of figure 5.7 with IS-CUTOFF(state, depth) and EVAL(state, player)
  * for IS-TERMINAL and UTILITY.
  *
  * The player to move in the state given to the search is MAX, and a state is a MAX node when that player is to
  * move in it, a MIN node otherwise, so that the players need not alternate.
  *
  * @author Donato Meoli
  */
object AlphaBetaCutoffSearch {

  type CutoffTest[STATE]              = (STATE, Int) => Boolean
  type EvaluationFunction[PLAYER, STATE] = (STATE, PLAYER) => UtilityValue

  /** The default cutoff test: the depth is above d, or the state is terminal. */
  def depthCutoff[PLAYER, STATE, ACTION](g: Game[PLAYER, STATE, ACTION], d: Int): CutoffTest[STATE] =
    (state, depth) => depth > d || g.isTerminalState(state)

  /** The default evaluation function: the utility of the game. */
  def utilityEvaluation[PLAYER, STATE, ACTION](g: Game[PLAYER, STATE, ACTION]): EvaluationFunction[PLAYER, STATE] =
    (state, player) => g.utility(state, player)

  /** The search cut off at depth d, with the utility as evaluation function. */
  def alphaBetaCutoffSearch[PLAYER, STATE, ACTION](
      g: Game[PLAYER, STATE, ACTION],
      noAction: ACTION,
      d: Int
  ): STATE => ACTION = withEvaluation(g, noAction, depthCutoff(g, d), utilityEvaluation(g))

  def withEvaluation[PLAYER, STATE, ACTION](
      g: Game[PLAYER, STATE, ACTION],
      noAction: ACTION,
      cutoffTest: CutoffTest[STATE],
      evalFn: EvaluationFunction[PLAYER, STATE]
  ): STATE => ACTION = { (state: STATE) =>
    val player = g.getPlayer(state)

    def value(s: STATE, alpha: Double, beta: Double, depth: Int): Double =
      if (cutoffTest(s, depth)) evalFn(s, player).value
      else if (g.getPlayer(s) == player) {
        @tailrec def maxValue(actions: List[ACTION], v: Double, a: Double): Double = actions match {
          case Nil => v
          case action :: rest =>
            val v2 = math.max(v, value(g.result(s, action), a, beta, depth + 1))
            if (v2 >= beta) v2 else maxValue(rest, v2, math.max(a, v2))
        }
        maxValue(g.getActions(s), Double.NegativeInfinity, alpha)
      } else {
        @tailrec def minValue(actions: List[ACTION], v: Double, b: Double): Double = actions match {
          case Nil => v
          case action :: rest =>
            val v2 = math.min(v, value(g.result(s, action), alpha, b, depth + 1))
            if (v2 <= alpha) v2 else minValue(rest, v2, math.min(b, v2))
        }
        minValue(g.getActions(s), Double.PositiveInfinity, beta)
      }

    // the root is a MAX node whose alpha is the best value so far, and the first action of the best value wins
    @tailrec def best(actions: List[ACTION], bestScore: Double, bestAction: ACTION): ACTION = actions match {
      case Nil => bestAction
      case action :: rest =>
        val v = value(g.result(state, action), bestScore, Double.PositiveInfinity, 1)
        if (v > bestScore) best(rest, v, action) else best(rest, bestScore, bestAction)
    }

    best(g.getActions(state), Double.NegativeInfinity, noAction)
  }
}
