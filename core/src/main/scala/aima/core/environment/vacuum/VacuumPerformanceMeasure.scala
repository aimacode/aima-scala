package aima.core.environment.vacuum

import aima.core.agent.{Agent, EnvironmentHistory, PerformanceMeasure}

import scala.util.Random

/**
  * The performance measure of the vacuum world (section 2.2.1 and 2.2.2 of the 4th edition, 2.2.1 of the 3rd): one
  * point for each clean square at each time step and, in the variant that penalizes the energy spent, minus one point
  * for each move.
  *
  * @author Donato Meoli
  */
class VacuumPerformanceMeasure(movePenalty: Boolean = false)
    extends PerformanceMeasure[VacuumEnvironment, VacuumPercept, VacuumAction] {

  def apply(history: EnvironmentHistory[VacuumEnvironment, VacuumPercept, VacuumAction]): Double =
    history.steps.map { step =>
      val moves = step.summary.actions.count {
        case _: MoveAction => true
        case _             => false
      }
      VacuumPerformanceMeasure.cleanSquares(step.environment) - (if (movePenalty) moves else 0)
    }.sum.toDouble
}

object VacuumPerformanceMeasure {
  def cleanSquares(environment: VacuumEnvironment): Int =
    environment.map.nodes.count(_.dirtStatus == CleanPercept)
}

/**
  * Configurations of the vacuum world for the environment simulator: a configuration places a new agent in a given
  * square of a map with a given dirt status.
  */
object VacuumEnvironments {
  type Placement = Agent[VacuumEnvironment, VacuumPercept, VacuumAction] => VacuumEnvironment

  def configuration(dirt: Vector[DirtPercept], location: Int): Placement = { agent =>
    VacuumEnvironment(VacuumMap(dirt.zipWithIndex.map {
      case (status, index) => VacuumMapNode(status, if (index == location) Some(agent) else None)
    }))
  }

  /** A configuration of the two squares with dirt and agent's location drawn from the given random generator. */
  def randomConfiguration(random: Random): Placement = {
    val dirt = Vector.fill[DirtPercept](2)(if (random.nextBoolean()) DirtyPercept else CleanPercept)
    configuration(dirt, random.nextInt(2))
  }
}
