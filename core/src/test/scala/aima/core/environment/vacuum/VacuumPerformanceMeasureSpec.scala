package aima.core.environment.vacuum

import aima.core.agent.{Actuator, Agent, AgentProgram, EnvironmentSimulator, Sensor}
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class VacuumPerformanceMeasureSpec extends Specification {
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

  val steps = 10

  // at each step the reflex agent perceives the dirt and its location, so it sucks (if dirty) and moves away
  "the reflex agent scores 2 per step when no square is dirty after its first step" in {
    val score = EnvironmentSimulator.testAgent(
      reflexAgent,
      List(
        configuration(Vector(CleanPercept, CleanPercept), 0),
        configuration(Vector(DirtyPercept, CleanPercept), 0)
      ),
      steps,
      new VacuumPerformanceMeasure
    )
    score must beEqualTo(2.0 * steps)
  }

  "the reflex agent loses one point when a dirty square is left after the first step" in {
    List(
      configuration(Vector(DirtyPercept, DirtyPercept), 0),
      configuration(Vector(CleanPercept, DirtyPercept), 0),
      configuration(Vector(DirtyPercept, CleanPercept), 1)
    ).map { env =>
      EnvironmentSimulator.testAgent(reflexAgent, List(env), steps, new VacuumPerformanceMeasure)
    } must beEqualTo(List.fill(3)(2.0 * steps - 1))
  }

  "the penalized measure charges the one move of each step" in {
    val score = EnvironmentSimulator.testAgent(
      reflexAgent,
      List(configuration(Vector(DirtyPercept, DirtyPercept), 0)),
      steps,
      new VacuumPerformanceMeasure(movePenalty = true)
    )
    score must beEqualTo(2.0 * steps - 1 - steps)
  }

  "the history holds the initial environment and one environment per step" in {
    val agent   = reflexAgent()
    val initial = configuration(Vector(DirtyPercept, DirtyPercept), 0)(agent)
    val history = EnvironmentSimulator.simulate(agent, initial, steps)
    history.states.size must beEqualTo(steps + 1)
    history.states.map(VacuumPerformanceMeasure.cleanSquares).take(3) must beEqualTo(List(0, 1, 2))
  }

  "the simulation stops when the environment reaches a terminal state" in {
    val agent   = reflexAgent()
    val initial = configuration(Vector(DirtyPercept, DirtyPercept), 0)(agent)
    // both squares are clean after two steps, and the third one is not taken
    val history = EnvironmentSimulator.simulate(agent, initial, steps, (e: VacuumEnvironment) =>
      VacuumPerformanceMeasure.cleanSquares(e) == 2)
    (history.steps.size must beEqualTo(2)) and
      (history.states.map(VacuumPerformanceMeasure.cleanSquares) must beEqualTo(List(0, 1, 2))) and
      (EnvironmentSimulator.simulate(agent, initial, steps, (_: VacuumEnvironment) => true).steps must beEmpty)
  }

  "compareAgents ranks the random agent below the reflex one on the same environments" in {
    val environments = {
      val random = new Random(42L)
      List.fill(10)(VacuumEnvironments.randomConfiguration(random))
    }
    val random = new Random(7L)
    val scores = EnvironmentSimulator.compareAgents(
      List(reflexAgent, () => vacuumAgent(new RandomVacuumAgentProgram(random))),
      environments,
      20,
      new VacuumPerformanceMeasure
    )
    scores.head must beLessThanOrEqualTo(40.0)
    scores(1) must beLessThan(scores.head)
  }
}
