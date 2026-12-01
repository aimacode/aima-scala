package aima.core.environment.wumpus

/**
  * A hybrid wumpus agent that, when no unvisited square is provably safe, takes the risk with the least probability
  * of death (exercise 13.31 of the 3rd edition), computed as in section 13.6: the pits are independent a priori, each
  * with probability pitProbability (except in [1,1]), the wumpus is equally likely in every square but [1,1], and
  * the posterior of a pit sums the prior of the pit configurations of the frontier that agree with the breezes
  * perceived, while that of the wumpus counts the squares that agree with the stenches. The logical part is that of
  * the [[OneCNFWumpusAgentProgram]] with the extra symbols, i.e., everything the percepts entail.
  *
  * @author Donato Meoli
  */
object ProbabilisticWumpusAgent {
  import WumpusKB._

  /** P(pit or wumpus) in every square, given the belief state (with the extra symbols). */
  def danger(grid: Grid, belief: WumpusLiterals.Literals, pitProbability: Double = 0.2): Map[Room, Double] =
    WumpusLiterals.models(grid, belief).fold(Map.empty[Room, Double]) { m =>
      val weights = m.pitModels.map(_.map(v => if (v) pitProbability else 1 - pitProbability).product)
      grid.rooms.map { r =>
        val pPit = m.pits.indexOf(r) match {
          case -1 => belief.get(pit(r)).fold(pitProbability)(v => if (v) 1.0 else 0.0)
          case i  => weights.zip(m.pitModels).collect { case (w, values) if values(i) => w }.sum / weights.sum
        }
        val pWumpus = if (m.wumpusSquares.contains(r)) 1.0 / m.wumpusSquares.size else 0.0
        r -> (1 - (1 - pPit) * (1 - pWumpus))
      }.toMap
    }

  /** The agent program, which takes the risk of least danger. */
  def program(grid: Grid, pitProbability: Double = 0.2): OneCNFWumpusAgentProgram = {
    import scala.math.Ordering.Double.TotalOrdering
    new OneCNFWumpusAgentProgram(grid, extraSymbols = true, chooseRisk = (state, candidates) => {
      val d = danger(grid, state.belief, pitProbability)
      candidates.minBy(r => d.getOrElse(r, 1.0))
    })
  }
}
