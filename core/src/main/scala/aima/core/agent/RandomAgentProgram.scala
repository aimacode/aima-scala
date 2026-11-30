package aima.core.agent

import scala.util.Random

/** An agent program that chooses an action at random, ignoring the percepts (section 2.4 of the 3rd and 4th
  * edition), as aima-python's RandomAgentProgram.
  *
  * @author Donato Meoli
  */
class RandomAgentProgram[PERCEPT, ACTION](actions: List[ACTION], random: Random) extends AgentProgram[PERCEPT, ACTION] {
  val agentFunction: AgentFunction = { _ =>
    actions(random.nextInt(actions.size))
  }
}
