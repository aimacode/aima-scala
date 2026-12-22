package aima.core.search.adversarial

/**
  * <pre>
  * function MINIMAX-DECISION(state) returns an action
  *   return arg max a &isin; ACTIONS(s) MIN-VALUE(RESULT(state, a))
  *
  * function MAX-VALUE(state) returns a utility value
  *   if TERMINAL-TEST(state) then return UTILITY(state)
  *   v &larr; -&infin;
  *   for each a in ACTIONS(state) do
  *     v &larr; MAX(v, MIN-VALUE(RESULT(s, a)))
  *   return v
  *
  * function MIN-VALUE(state) returns a utility value
  *   if TERMINAL-TEST(state) then return UTILITY(state)
  *   v &larr; &infin;
  *   for each a in ACTIONS(state) do
  *     v &larr; MIN(v, MAX-VALUE(RESULT(s, a)))
  *   return v
  * </pre>
  *
  * Figure 5.3 (3rd edition; 5.3 in the 4th edition as MINIMAX-SEARCH).
  *
  * The utility is that of the player to move in the state given to the search, as UTILITY(state, player) in the
  * 4th edition, so that the search plays for either player of a zero-sum game.
  *
  * @author Donato Meoli
  * @author Aditya Lahiri
  * @author Shawn Garner
  */
object MinimaxDecision {
  import scala.math.Ordering.Double.IeeeOrdering

  def minMaxDecision[PLAYER, STATE, ACTION](
      g: Game[PLAYER, STATE, ACTION],
      noAction: ACTION
  ): (STATE) => ACTION = {
    def maxValue(state: STATE, player: PLAYER): UtilityValue =
      if (g.isTerminalState(state)) g.utility(state, player)
      else
        g.getActions(state).foldLeft(UtilityValue(Double.NegativeInfinity)) { (v, a) =>
          val w = minValue(g.result(state, a), player)
          if (w > v) w else v
        }

    def minValue(state: STATE, player: PLAYER): UtilityValue =
      if (g.isTerminalState(state)) g.utility(state, player)
      else
        g.getActions(state).foldLeft(UtilityValue(Double.PositiveInfinity)) { (v, a) =>
          val w = maxValue(g.result(state, a), player)
          if (w < v) w else v
        }

    (state: STATE) =>
      g.getActions(state) match {
        case Nil     => noAction
        case actions => actions.maxBy(a => minValue(g.result(state, a), g.getPlayer(state)))
      }
  }
}
