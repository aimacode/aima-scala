package aima.core.search.adversarial

import scala.math.Ordering.Double.TotalOrdering

/** A game with chance nodes (section 5.5 of the 3rd edition, 5.5 of the 4th edition), as aima-python's
  * StochasticGame: after each move a chance event (e.g., a roll of the dice) chooses among the outcomes of the
  * state, each with its probability, and the actions of a state depend on the outcome that led to it.
  */
trait StochasticGame[PLAYER, STATE, ACTION, CHANCE] extends Game[PLAYER, STATE, ACTION] {

  /** The chance events that can follow the state. */
  def chances(state: STATE): List[CHANCE]

  /** The state after the chance event. */
  def outcome(state: STATE, chance: CHANCE): STATE

  /** The probability of the chance event. */
  def probability(chance: CHANCE): Double
}

/**
  * <pre>
  * EXPECTIMINIMAX(s) =
  *   UTILITY(s, MAX)                                     if IS-TERMINAL(s)
  *   max<sub>a</sub> EXPECTIMINIMAX(RESULT(s, a))                 if TO-MOVE(s) = MAX
  *   min<sub>a</sub> EXPECTIMINIMAX(RESULT(s, a))                 if TO-MOVE(s) = MIN
  *   &sum;<sub>r</sub> P(r) EXPECTIMINIMAX(RESULT(s, r))              if TO-MOVE(s) = CHANCE
  * </pre>
  *
  * Section 5.5.1 of the 3rd edition (5.5.1 of the 4th edition), as aima-python's expect_minmax: the decision of MAX
  * is the action whose chance node has the highest expected value.
  *
  * The state given to the search is a decision node, its chance event already happened, and the player to move in
  * it is MAX; each move leads to a chance node, unless it ends the game, and each outcome of a chance node to a
  * decision node, which is a MAX node if that player is to move in it and a MIN node otherwise. A decision node with
  * no actions is valued by its utility.
  *
  * @author Donato Meoli
  */
object Expectiminimax {

  def expectiminimaxDecision[PLAYER, STATE, ACTION, CHANCE](
      g: StochasticGame[PLAYER, STATE, ACTION, CHANCE],
      noAction: ACTION
  ): STATE => ACTION = { (state: STATE) =>
    val chanceValue = values(g, g.getPlayer(state))._2
    g.getActions(state) match {
      case Nil     => noAction
      case actions => actions.maxBy(a => chanceValue(g.result(state, a)))
    }
  }

  /** The expectiminimax value of a decision node for the player to move in it. */
  def expectiminimaxValue[PLAYER, STATE, ACTION, CHANCE](
      g: StochasticGame[PLAYER, STATE, ACTION, CHANCE],
      state: STATE
  ): Double = values(g, g.getPlayer(state))._1(state)

  /** The value functions of the decision nodes and of the chance nodes, for the player MAX. */
  private def values[PLAYER, STATE, ACTION, CHANCE](
      g: StochasticGame[PLAYER, STATE, ACTION, CHANCE],
      maxPlayer: PLAYER
  ): (STATE => Double, STATE => Double) = {
    def decisionValue(s: STATE): Double =
      if (g.isTerminalState(s)) g.utility(s, maxPlayer).value
      else
        g.getActions(s).map(a => chanceValue(g.result(s, a))) match {
          case Nil                          => g.utility(s, maxPlayer).value
          case vs if g.getPlayer(s) == maxPlayer => vs.max
          case vs                           => vs.min
        }

    def chanceValue(s: STATE): Double =
      if (g.isTerminalState(s)) g.utility(s, maxPlayer).value
      else g.chances(s).map(r => g.probability(r) * decisionValue(g.outcome(s, r))).sum

    ((s: STATE) => decisionValue(s), (s: STATE) => chanceValue(s))
  }
}
