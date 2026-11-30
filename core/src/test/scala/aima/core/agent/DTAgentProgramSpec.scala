package aima.core.agent

import org.specs2.mutable.Specification

/**
  * A robot in one of two squares, Left or Right, with a noisy sensor that reports the right square 90% of the time;
  * it can Stay or Switch square, and only the Right square has utility.
  */
object TwoSquares {
  sealed trait Square
  case object LeftSquare  extends Square
  case object RightSquare extends Square

  sealed trait Move
  case object Stay   extends Move
  case object Switch extends Move

  def transition(s: Square, m: Move): Map[Square, Double] = (s, m) match {
    case (_, Stay)             => Map(s -> 1.0)
    case (LeftSquare, Switch)  => Map(RightSquare -> 1.0)
    case (RightSquare, Switch) => Map(LeftSquare -> 1.0)
  }

  def sensor(reading: Square, s: Square): Double = if (reading == s) 0.9 else 0.1

  def utility(s: Square): Double = if (s == RightSquare) 1.0 else 0.0

  val program = new DTAgentProgram[Square, Move, Square](List(Stay, Switch), transition, sensor, utility)

  val uniform: Map[Square, Double] = Map(LeftSquare -> 0.5, RightSquare -> 0.5)
}

/**
  * @author Donato Meoli
  */
class DTAgentProgramSpec extends Specification {
  import TwoSquares._

  "DT-AGENT" should {
    "switch to the right square when its sensor reads left" in {
      val (move, state) = program.agentFunction(LeftSquare, program.initialState(uniform))
      move must_== Switch
      state.beliefState(LeftSquare) must beCloseTo(0.9, 1e-9)
    }
    "predict the outcome of its last action before reading the sensor again" in {
      val (_, first)   = program.agentFunction(LeftSquare, program.initialState(uniform))
      val (move, next) = program.agentFunction(RightSquare, first)
      // after Switch the robot is on the right with probability 0.9, and the reading brings it to 0.81 / 0.82
      move must_== Stay
      next.beliefState(RightSquare) must beCloseTo(0.81 / 0.82, 1e-9)
    }
    "compute the expected utility of each action from its belief state" in {
      val b = Map[Square, Double](LeftSquare -> 0.25, RightSquare -> 0.75)
      (program.expectedUtility(b, Stay), program.expectedUtility(b, Switch)) must_== ((0.75, 0.25))
    }
  }
}
