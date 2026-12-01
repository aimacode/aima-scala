package aima.core.exercises

import aima.core.learning.reinforcement.FourByThreeWorld.{Cell, Move}
import aima.core.learning.reinforcement._
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises of chapter 21 (Reinforcement Learning) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises21Spec extends Specification {

  // 21-Reinforcement-Learning/ex_1
  "ch21_ex1: passive ADP, TD and direct utility estimation approach the utilities of policy evaluation" in {
    val world = FourByThreeWorld.environment
    val pi    = FourByThreeWorld.optimalPolicy
    // policy evaluation on the true model, with discount 1
    val evaluated = (1 to 1000).foldLeft(FourByThreeWorld.cells.map(_ -> 0.0).toMap) { (u, _) =>
      FourByThreeWorld.cells.map { c =>
        val future = pi.get(c).fold(0.0)(m => FourByThreeWorld.transition(c, m).map { case (n, p) => p * u(n) }.sum)
        c -> (FourByThreeWorld.reward(c) + future)
      }.toMap
    }
    // the states that the policy visits often from (1, 1)
    val path = List(Cell(1, 1), Cell(1, 2), Cell(1, 3), Cell(2, 3), Cell(3, 3))
    def farthest(u: Map[Cell, Double]): Double = path.map(c => math.abs(u.getOrElse(c, 0.0) - evaluated(c))).max

    val adp = world.runTrials(new PassiveADPAgent[Cell, Move](pi, world.isTerminal, 1.0), PassiveADPAgentState[Cell, Move], 500, new Random(211L))
    val td  = world.runTrials(new PassiveTDAgent[Cell, Move](pi, world.isTerminal, 1.0), PassiveTDAgentState[Cell, Move], 2000, new Random(212L))
    val due = world.runTrials(new PassiveDUEAgent[Cell, Move](pi, world.isTerminal, 1.0), PassiveDUEAgentState[Cell], 500, new Random(213L))
    evaluated(Cell(1, 1)) must beCloseTo(0.705, 0.002)
    farthest(adp.u) must beLessThan(0.1)
    farthest(td.u) must beLessThan(0.1)
    farthest(due.u) must beLessThan(0.1)
  }
}
