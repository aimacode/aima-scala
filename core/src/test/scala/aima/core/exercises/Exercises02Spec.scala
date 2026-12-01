package aima.core.exercises

import aima.core.agent.{Actuator, Agent, AgentProgram, EnvironmentSimulator, Sensor}
import aima.core.environment.vacuum._
import org.specs2.mutable.Specification

/**
 * Tests of the exercises of chapter 2 (Intelligent Agents) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises02Spec extends Specification {
  import VacuumEnvironments.configuration

  def vacuumAgent(
      program: AgentProgram[VacuumPercept, VacuumAction]
  ): Agent[VacuumEnvironment, VacuumPercept, VacuumAction] =
    new Agent[VacuumEnvironment, VacuumPercept, VacuumAction] {
      val agentProgram = program
      val actuators =
        List[Actuator[VacuumEnvironment, VacuumAction]](new SuckerActuator(this), new MoveActuator(this))
      lazy val sensors = List[Sensor[VacuumEnvironment, VacuumPercept]](
        new DirtSensor(this),
        new AgentLocationSensor(this)
      )
    }

  val reflexAgent: () => Agent[VacuumEnvironment, VacuumPercept, VacuumAction] =
    () => vacuumAgent(new SimpleReflexVacuumAgentProgram)

  val dirtStatuses: List[Vector[DirtPercept]] = for {
    a <- List[DirtPercept](CleanPercept, DirtyPercept)
    b <- List[DirtPercept](CleanPercept, DirtyPercept)
  } yield Vector(a, b)

  val allConfigurations: List[VacuumEnvironments.Placement] = for {
    dirt     <- dirtStatuses
    location <- List(0, 1)
  } yield configuration(dirt, location)

  /** The score recomputed from the states of the history: one point per clean square after each step. */
  def recomputedScore(agent: Agent[VacuumEnvironment, VacuumPercept, VacuumAction], place: VacuumEnvironments.Placement, steps: Int): (Double, VacuumEnvironment) = {
    val history = EnvironmentSimulator.simulate(agent, place(agent), steps)
    val score   = history.states.drop(1).map(VacuumPerformanceMeasure.cleanSquares).sum.toDouble
    (score, history.states.last)
  }

  // 2-Intelligent-Agent/ex_11
  "ch02_ex11: the simulator scores a run with the clean squares of every step of its history" in {
    val steps = 7
    allConfigurations.forall { place =>
      val (score, _) = recomputedScore(reflexAgent(), place, steps)
      EnvironmentSimulator.testAgent(reflexAgent, List(place), steps, new VacuumPerformanceMeasure) == score
    } must beTrue
  }

  // 2-Intelligent-Agent/ex_12
  "ch02_ex12: the reflex agent cleans every one of the 8 configurations, with the average score recomputed" in {
    val steps = 10
    val runs  = allConfigurations.map(place => recomputedScore(reflexAgent(), place, steps))
    runs.forall { case (_, last) => last.isClean() } must beTrue
    val average = runs.map(_._1).sum / runs.size
    EnvironmentSimulator.testAgent(reflexAgent, allConfigurations, steps, new VacuumPerformanceMeasure) must
      beCloseTo(average, 1e-9)
  }
}
