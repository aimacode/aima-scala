package aima.core.environment.xy

import aima.core.agent.{AgentProgram, EnvironmentSimulator}
import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class XYEnvironmentSpec extends Specification {

  case object Gold extends Thing {
    override def grabbable: Boolean = true
  }

  /** An agent program that executes a fixed list of actions, then does nothing. */
  def scripted(actions: List[XYAction]): AgentProgram[XYPercept, XYAction] = new AgentProgram[XYPercept, XYAction] {
    private var remaining: List[XYAction] = actions
    val agentFunction: AgentFunction = { _ =>
      remaining match {
        case next :: rest =>
          remaining = rest
          next
        case Nil => NoOp
      }
    }
  }

  // a 5 x 5 grid with walls around it, so the free squares are those from (1, 1) to (3, 3)
  val walled: XYEnvironment = XYEnvironment(5, 5).addWalls

  "An XY environment" should {
    "keep only the inner squares in bounds once walled" in {
      (walled.isInbounds(XYLocation(1, 1)) must beTrue) and (walled.isInbounds(XYLocation(3, 3)) must beTrue) and
        (walled.isInbounds(XYLocation(0, 2)) must beFalse) and (walled.isInbounds(XYLocation(4, 2)) must beFalse) and
        (walled.things must haveSize(16))
    }
    "perceive the things within the radius, closer things with larger numbers" in {
      val env = walled.addThing(Gold, XYLocation(2, 2))
      (env.thingsNear(XYLocation(2, 2)).filter(_._1 == Gold) must_== List((Gold, 1))) and
        (env.thingsNear(XYLocation(2, 1)).count(_._1 == Gold) must_== 1) and
        (env.thingsNear(XYLocation(3, 3)).count(_._1 == Gold) must_== 0) and
        (env.thingsNear(XYLocation(1, 1)).map(_._1).count(_.obstacle) must_== 2)
    }
    "place a new agent on the first free square, heading east" in {
      val agent = new XYAgent(scripted(Nil))
      walled.addAgent(agent).agents.get(agent) must_== Some(XYBody(XYLocation(1, 1), East))
    }
    "stay as it is without agents, giving no percept to an agent it does not hold and ignoring its actions" in {
      val stranger = new XYAgent(scripted(List(Forward)))
      (walled.agents must beEmpty) and (walled.percept(stranger) must beNone) and
        (walled.execute(stranger, Forward) must_== walled) and (walled.removeAgent(stranger) must_== walled) and
        (EnvironmentSimulator.simulate(stranger, walled, 3).states.distinct must_== List(walled))
    }
    "move an agent forward and turn it, and bump it against the walls" in {
      val agent = new XYAgent(scripted(List(Forward, Forward, Forward, TurnRight, Forward)))
      val history = EnvironmentSimulator.simulate(agent, walled.addAgent(agent, XYLocation(1, 1), East), 5)
      val bodies  = history.states.flatMap(_.agents.get(agent))
      (bodies.map(_.location) must_== List(
        XYLocation(1, 1),
        XYLocation(2, 1),
        XYLocation(3, 1),
        XYLocation(3, 1),
        XYLocation(3, 1),
        XYLocation(3, 2)
      )) and
        (bodies.map(_.bump) must_== List(false, false, false, true, false, false)) and
        (bodies.last.heading must_== South)
    }
    "let an agent carry a thing it grabbed and release it elsewhere" in {
      val agent = new XYAgent(scripted(List(Grab, Forward, Forward, Release)))
      val initial = walled.addThing(Gold, XYLocation(1, 2)).addAgent(agent, XYLocation(1, 2), East)
      val history = EnvironmentSimulator.simulate(agent, initial, 4)
      val afterGrab = history.steps.head.environment
      val finish    = history.steps.last.environment
      (afterGrab.thingsAt(XYLocation(1, 2)) must beEmpty) and
        (afterGrab.agents(agent).holding must_== List(Gold)) and
        (finish.thingsAt(XYLocation(3, 2)) must_== List(Gold)) and
        (finish.agents(agent).holding must beEmpty)
    }
    "perceive the bump of the last move" in {
      val agent = new XYAgent(scripted(Nil))
      val env   = walled.addAgent(agent, XYLocation(1, 1), North).execute(agent, Forward)
      env.percept(agent).map(_.bump) must_== Some(true)
    }
  }
}
