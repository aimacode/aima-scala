package aima.core.search.adversarial

import scala.annotation.tailrec

/**
  * <pre>
  * function ALPHA-BETA-SEARCH(game, state) returns an action
  *   player &larr; game.TO-MOVE(state)
  *   value, move &larr; MAX-VALUE(game, state, -&infin;, +&infin;)
  *   return move
  *
  * function MAX-VALUE(game, state, &alpha;, &beta;) returns a (utility, move) pair
  *   if game.IS-TERMINAL(state) then return game.UTILITY(state, player), null
  *   v &larr; -&infin;
  *   for each a in game.ACTIONS(state) do
  *     v2, a2 &larr; MIN-VALUE(game, game.RESULT(state, a), &alpha;, &beta;)
  *     if v2 &gt; v then
  *       v, move &larr; v2, a
  *       &alpha; &larr; MAX(&alpha;, v)
  *     if v &ge; &beta; then return v, move
  *   return v, move
  *
  * function MIN-VALUE(game, state, &alpha;, &beta;) returns a (utility, move) pair
  *   if game.IS-TERMINAL(state) then return game.UTILITY(state, player), null
  *   v &larr; +&infin;
  *   for each a in game.ACTIONS(state) do
  *     v2, a2 &larr; MAX-VALUE(game, game.RESULT(state, a), &alpha;, &beta;)
  *     if v2 &lt; v then
  *       v, move &larr; v2, a
  *       &beta; &larr; MIN(&beta;, v)
  *     if v &le; &alpha; then return v, move
  *   return v, move
  * </pre>
  *
  * Figure 5.7 (3rd edition; 5.7 in the 4th edition).
  *
  * As in [[MinimaxDecision]], the utility is that of the player to move in the state given to the search.
  *
  * @author Donato Meoli
  */
object AlphaBetaSearch {
  import scala.math.Ordering.Double.IeeeOrdering

  def alphaBetaSearch[PLAYER, STATE, ACTION](
      g: Game[PLAYER, STATE, ACTION],
      noAction: ACTION
  ): (STATE) => ACTION = {
    def maxValue(state: STATE, alpha: UtilityValue, beta: UtilityValue, player: PLAYER): (UtilityValue, ACTION) = {
      @tailrec def loop(actions: List[ACTION], v: UtilityValue, move: ACTION, a: UtilityValue): (UtilityValue, ACTION) =
        actions match {
          case Nil => (v, move)
          case action :: rest =>
            val v2                      = minValue(g.result(state, action), a, beta, player)._1
            val (updatedV, updatedMove) = if (v2 > v) (v2, action) else (v, move)
            if (!(updatedV < beta)) (updatedV, updatedMove)
            else loop(rest, updatedV, updatedMove, if (updatedV > a) updatedV else a)
        }

      if (g.isTerminalState(state)) (g.utility(state, player), noAction)
      else loop(g.getActions(state), UtilityValue(Double.NegativeInfinity), noAction, alpha)
    }

    def minValue(state: STATE, alpha: UtilityValue, beta: UtilityValue, player: PLAYER): (UtilityValue, ACTION) = {
      @tailrec def loop(actions: List[ACTION], v: UtilityValue, move: ACTION, b: UtilityValue): (UtilityValue, ACTION) =
        actions match {
          case Nil => (v, move)
          case action :: rest =>
            val v2                      = maxValue(g.result(state, action), alpha, b, player)._1
            val (updatedV, updatedMove) = if (v2 < v) (v2, action) else (v, move)
            if (!(updatedV > alpha)) (updatedV, updatedMove)
            else loop(rest, updatedV, updatedMove, if (updatedV < b) updatedV else b)
        }

      if (g.isTerminalState(state)) (g.utility(state, player), noAction)
      else loop(g.getActions(state), UtilityValue(Double.PositiveInfinity), noAction, beta)
    }

    (state: STATE) =>
      maxValue(state, UtilityValue(Double.NegativeInfinity), UtilityValue(Double.PositiveInfinity), g.getPlayer(state))._2
  }
}
