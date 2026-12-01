package aima.core.search.adversarial

/** A game whose result depends on the state: a counter that each player raises by 1 or 2,
  * and the player who brings it to 4 or more loses (utility for MAX).
  *
  * @author Donato Meoli
  */
object CounterGame extends Game[String, (Int, String), Int] {
  def initialState: (Int, String)                              = (0, "MAX")
  def getPlayer(state: (Int, String)): String                  = state._2
  def getActions(state: (Int, String)): List[Int]              = List(1, 2)
  def result(state: (Int, String), action: Int): (Int, String) =
    (state._1 + action, if (state._2 == "MAX") "MIN" else "MAX")
  def isTerminalState(state: (Int, String)): Boolean = state._1 >= 4
  def getUtility(state: (Int, String)): UtilityValue =
    UtilityValue(if (state._2 == "MAX") 1 else -1) // the player who just moved has lost
}
