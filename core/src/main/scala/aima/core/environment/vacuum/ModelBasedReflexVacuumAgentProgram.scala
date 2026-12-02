package aima.core.environment.vacuum

import aima.core.agent.{ModelBasedReflexAgentProgram}
import ModelBasedReflexVacuumAgentProgram._

object ModelBasedReflexVacuumAgentProgram {
  val MOVE_BATTERY_COST = 2
  val SUCK_BATTERY_COST = 1
}

final case class VacuumWorldState(
    locationA: Boolean = false,
    locationB: Boolean = false,
    dirty: Boolean = true,
    batteryLife: Int = 100,
    cleanA: Boolean = false,
    cleanB: Boolean = false
) {

  /** The state where the square of the agent, if its location is known, is known to be clean or not. */
  def withCurrentSquare(clean: Boolean): VacuumWorldState =
    copy(cleanA = if (locationA) clean else cleanA, cleanB = if (locationB) clean else cleanB)
}

/**
  * The model-based reflex agent of figure 2.12 (3rd and 4th edition) for the vacuum world. Its state remembers which
  * squares it knows to be clean, after perceiving them clean or sucking them, so that it stops once both are, as
  * the model-based vacuum agent of aima-python does.
  *
  * @author Shawn Garner
  */
class ModelBasedReflexVacuumAgentProgram
    extends ModelBasedReflexAgentProgram[VacuumPercept, VacuumAction, VacuumWorldState] {

  val model: Model = {
    case (currentState, RightMoveAction) =>
      currentState.copy(
        locationA = false,
        locationB = true,
        dirty = true,
        batteryLife = currentState.batteryLife - MOVE_BATTERY_COST
      )
    case (currentState, LeftMoveAction) =>
      currentState.copy(
        locationA = true,
        locationB = false,
        dirty = true,
        batteryLife = currentState.batteryLife - MOVE_BATTERY_COST
      )
    case (currentState, Suck) =>
      currentState
        .copy(dirty = false, batteryLife = currentState.batteryLife - SUCK_BATTERY_COST)
        .withCurrentSquare(clean = true)
    case (currentState, NoAction) => currentState
  }

  lazy val noAction: VacuumAction = NoAction

  val rules: RuleMatch = {
    case s if s.batteryLife < 10   => NoAction // too costly to continue
    case s if s.cleanA && s.cleanB => NoAction // both squares known to be clean: nothing is left to do
    case s if s.dirty              => Suck
    case s if s.locationA          => RightMoveAction
    case s if s.locationB          => LeftMoveAction
    case _                         => NoAction // location not perceived yet
  }

  lazy val initialState: VacuumWorldState = VacuumWorldState()
  val updateState: UpdateState = { (s: VacuumWorldState, a: VacuumAction, p: VacuumPercept, m: Model) =>
    val s2 = m(s, a)
    p match {
      case CleanPercept     => s2.copy(dirty = false).withCurrentSquare(clean = true)
      case DirtyPercept     => s2.copy(dirty = true).withCurrentSquare(clean = false)
      case LocationAPercept => s2.copy(locationA = true, locationB = false)
      case LocationBPercept => s2.copy(locationB = true, locationA = false)
      case _                => s2
    }
  }
}
