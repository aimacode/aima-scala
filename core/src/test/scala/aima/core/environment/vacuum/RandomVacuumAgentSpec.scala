package aima.core.environment.vacuum

import aima.core.agent.{Actuator, Agent, RandomAgentProgram, Sensor}
import org.specs2.mutable.Specification

import scala.annotation.tailrec
import scala.util.Random

/**
 * @author Donato Meoli
 */
class RandomVacuumAgentSpec extends Specification {

  def randomAgent(seed: Long): Agent[VacuumEnvironment, VacuumPercept, VacuumAction] =
    new Agent[VacuumEnvironment, VacuumPercept, VacuumAction] {
      val agentProgram = new RandomVacuumAgentProgram(new Random(seed))
      val actuators =
        List[Actuator[VacuumEnvironment, VacuumAction]](new SuckerActuator(this), new MoveActuator(this))
      lazy val sensors = List[Sensor[VacuumEnvironment, VacuumPercept]](
        new DirtSensor(this),
        new AgentLocationSensor(this)
      )
    }

  "the random vacuum agent must eventually clean the two dirty squares" in {
    val agent = randomAgent(42L)

    @tailrec def run(env: VacuumEnvironment, steps: Int): Boolean =
      if (env.isClean()) true
      else if (steps == 0) false
      else run(agent.run(env)._1, steps - 1)

    val dirty = VacuumEnvironment(VacuumMap(Vector(VacuumMapNode(DirtyPercept), VacuumMapNode(DirtyPercept))))
    run(dirty.addAgent(agent), 1000) must beTrue
  }

  "the random agent program must choose among its actions, the same ones from the same seed" in {
    val actions = List("Right", "Left", "Suck", "NoOp")
    def choices(seed: Long): List[String] = {
      val program = new RandomAgentProgram[Int, String](actions, new Random(seed))
      (1 to 50).toList.map(program.agentFunction)
    }
    choices(7L).forall(actions.contains) must beTrue
    choices(7L) must beEqualTo(choices(7L))
    choices(7L).distinct.size must beGreaterThan(1)
  }
}
