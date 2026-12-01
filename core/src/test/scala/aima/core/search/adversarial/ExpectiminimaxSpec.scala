package aima.core.search.adversarial

import org.specs2.mutable.Specification

/** A game tree with chance nodes, as in figure 5.11 of the 3rd edition (5.13 of the 4th): MAX moves L or R to a
  * chance node, where a low roll comes with probability 0.75 and a high roll with probability 0.25, then MIN moves
  * x or y to a leaf (utilities for MAX).
  *
  * @author Donato Meoli
  */
object ChanceTreeGame extends StochasticGame[String, String, String, String] {
  val leaves: Map[String, Double] = Map(
    "BLx" -> 2.0,
    "BLy" -> 4.0,
    "BHx" -> 6.0,
    "BHy" -> 8.0,
    "CLx" -> 1.0,
    "CLy" -> 9.0,
    "CHx" -> 12.0,
    "CHy" -> 13.0
  )

  def initialState: String                       = "A"
  def getPlayer(state: String): String           = if (state.length == 2) "MIN" else "MAX"
  def getActions(state: String): List[String] = state match {
    case "A"                   => List("L", "R")
    case s if s.length == 2    => List("x", "y")
    case _                     => Nil
  }
  def result(state: String, action: String): String = state match {
    case "A" => if (action == "L") "B" else "C"
    case s   => s + action
  }
  def isTerminalState(state: String): Boolean        = leaves.contains(state)
  def getUtility(state: String): UtilityValue        = UtilityValue(leaves.getOrElse(state, 0.0))
  override def utility(state: String, player: String): UtilityValue =
    UtilityValue(if (player == "MAX") getUtility(state).value else -getUtility(state).value)

  def chances(state: String): List[String]           = List("L", "H")
  def outcome(state: String, chance: String): String = state + chance
  def probability(chance: String): Double            = if (chance == "L") 0.75 else 0.25
}

class ExpectiminimaxSpec extends Specification {

  "expectiminimax" should {
    "value the chance nodes by their expected value" in {
      // B = 0.75 * min(2, 4) + 0.25 * min(6, 8) = 3, C = 0.75 * min(1, 9) + 0.25 * min(12, 13) = 3.75
      Expectiminimax.expectiminimaxValue(ChanceTreeGame, "A") must beEqualTo(3.75)
    }
    "choose the move of the highest expected value, not the one of the best worst case" in {
      Expectiminimax.expectiminimaxDecision(ChanceTreeGame, "none")("A") must beEqualTo("R")
    }
    "choose the move of MIN when MIN is to move" in {
      Expectiminimax.expectiminimaxDecision(ChanceTreeGame, "none")("CH") must beEqualTo("x")
      Expectiminimax.expectiminimaxValue(ChanceTreeGame, "CH") must beEqualTo(-12.0)
    }
  }
}
