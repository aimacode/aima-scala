package aima.core.environment.xy

import aima.core.agent.{Actuator, Agent, AgentProgram, Environment, Sensor}

/** A square of the plane of an [[XYEnvironment]]; y grows downwards, as the rows of a grid. */
final case class XYLocation(x: Int, y: Int) {
  def distanceSquared(other: XYLocation): Int = (x - other.x) * (x - other.x) + (y - other.y) * (y - other.y)
}

/** The heading of an agent; North is towards smaller y, as aima-python's "up". */
sealed trait Heading {
  def turnRight: Heading
  def turnLeft: Heading
  def forward(from: XYLocation): XYLocation
}
case object North extends Heading {
  def turnRight: Heading                    = East
  def turnLeft: Heading                     = West
  def forward(from: XYLocation): XYLocation = from.copy(y = from.y - 1)
}
case object East extends Heading {
  def turnRight: Heading                    = South
  def turnLeft: Heading                     = North
  def forward(from: XYLocation): XYLocation = from.copy(x = from.x + 1)
}
case object South extends Heading {
  def turnRight: Heading                    = West
  def turnLeft: Heading                     = East
  def forward(from: XYLocation): XYLocation = from.copy(y = from.y + 1)
}
case object West extends Heading {
  def turnRight: Heading                    = North
  def turnLeft: Heading                     = South
  def forward(from: XYLocation): XYLocation = from.copy(x = from.x - 1)
}

/** A physical object of an [[XYEnvironment]]: an obstacle stops the agents, a grabbable thing can be carried. */
trait Thing {
  def obstacle: Boolean  = false
  def grabbable: Boolean = false
}
final case class Wall() extends Thing {
  override def obstacle: Boolean = true
}

sealed trait XYAction
case object TurnRight extends XYAction
case object TurnLeft  extends XYAction
case object Forward   extends XYAction
case object Grab      extends XYAction
case object Release   extends XYAction
case object NoOp      extends XYAction

/**
  * What an agent perceives: each thing within the perceptible distance, with the square of that distance minus the
  * square of its distance from the agent (so the closer things have the larger numbers), and whether its last move
  * bumped into an obstacle.
  */
final case class XYPercept(things: List[(Thing, Int)], bump: Boolean)

/** The body of an agent in the environment: where it is, where it heads and what it carries. */
final case class XYBody(location: XYLocation, heading: Heading, holding: List[Thing] = Nil, bump: Boolean = false)

/** An agent whose sensor perceives the [[XYPercept]] and whose actuator executes its actions in the environment. */
class XYAgent(val agentProgram: AgentProgram[XYPercept, XYAction])
    extends Agent[XYEnvironment, XYPercept, XYAction] {
  private val self: XYAgent = this

  val sensors: List[Sensor[XYEnvironment, XYPercept]] = List(new Sensor[XYEnvironment, XYPercept] {
    def perceive(e: XYEnvironment): Option[XYPercept] = e.percept(self)
  })
  val actuators: List[Actuator[XYEnvironment, XYAction]] = List(new Actuator[XYEnvironment, XYAction] {
    def act(action: XYAction, e: XYEnvironment): XYEnvironment = e.execute(self, action)
  })
}

/**
  * An environment on a two-dimensional grid of width x height squares (aima-python's XYEnvironment, section 2.4 of
  * the 4th edition): things and agents stand on squares, an agent perceives the things within a radius, turns, moves
  * forward unless an obstacle is in the way, and grabs and releases the grabbable things of its square, which move
  * with it.
  *
  * @author Donato Meoli
  */
final case class XYEnvironment(
    width: Int,
    height: Int,
    things: List[(Thing, XYLocation)] = Nil,
    agents: Map[Agent[XYEnvironment, XYPercept, XYAction], XYBody] = Map.empty,
    perceptibleDistance: Int = 1,
    walled: Boolean = false
) extends Environment[XYEnvironment, XYPercept, XYAction] {

  private val border: Int = if (walled) 1 else 0

  def isInbounds(location: XYLocation): Boolean =
    location.x >= border && location.x < width - border && location.y >= border && location.y < height - border

  def thingsAt(location: XYLocation): List[Thing] = things.collect { case (t, l) if l == location => t }

  def thingsNear(location: XYLocation, radius: Int = perceptibleDistance): List[(Thing, Int)] =
    things.collect {
      case (t, l) if l.distanceSquared(location) <= radius * radius => (t, radius * radius - l.distanceSquared(location))
    }

  def isBlocked(location: XYLocation): Boolean = thingsAt(location).exists(_.obstacle)

  /** Adds a thing on a square inside the bounds; a thing outside them is ignored. */
  def addThing(thing: Thing, location: XYLocation): XYEnvironment =
    if (isInbounds(location)) copy(things = things :+ (thing -> location)) else this

  /** Puts walls around the whole perimeter: the squares inside them are then the only ones in bounds. */
  def addWalls: XYEnvironment = {
    val perimeter = for {
      x <- 0 until width
      y <- 0 until height
      if x == 0 || y == 0 || x == width - 1 || y == height - 1
    } yield (Wall(): Thing) -> XYLocation(x, y)
    copy(things = things ++ perimeter, walled = true)
  }

  /** Places the agent on the given square with the given heading. */
  def addAgent(
      agent: Agent[XYEnvironment, XYPercept, XYAction],
      location: XYLocation,
      heading: Heading
  ): XYEnvironment = copy(agents = agents.updated(agent, XYBody(location, heading)))

  /** Places the agent, heading east, on the first free square in bounds, row by row. */
  def addAgent(agent: Agent[XYEnvironment, XYPercept, XYAction]): XYEnvironment = {
    val free = for {
      y <- (0 until height).iterator
      x <- (0 until width).iterator
      l = XYLocation(x, y)
      if isInbounds(l) && !isBlocked(l)
    } yield l
    addAgent(agent, free.next(), East)
  }

  /** Removes the agent and the things it carries. */
  def removeAgent(agent: Agent[XYEnvironment, XYPercept, XYAction]): XYEnvironment = copy(agents = agents - agent)

  def percept(agent: Agent[XYEnvironment, XYPercept, XYAction]): Option[XYPercept] =
    agents.get(agent).map(body => XYPercept(thingsNear(body.location), body.bump))

  def execute(agent: Agent[XYEnvironment, XYPercept, XYAction], action: XYAction): XYEnvironment =
    agents.get(agent) match {
      case None => this
      case Some(body) =>
        val still = body.copy(bump = false)
        action match {
          case TurnRight => copy(agents = agents.updated(agent, still.copy(heading = body.heading.turnRight)))
          case TurnLeft  => copy(agents = agents.updated(agent, still.copy(heading = body.heading.turnLeft)))
          case Forward =>
            val destination = body.heading.forward(body.location)
            if (!isInbounds(destination) || isBlocked(destination))
              copy(agents = agents.updated(agent, still.copy(bump = true)))
            else copy(agents = agents.updated(agent, still.copy(location = destination)))
          case Grab =>
            things.indexWhere { case (t, l) => l == body.location && t.grabbable } match {
              case -1 => copy(agents = agents.updated(agent, still))
              case i =>
                val (thing, _) = things(i)
                copy(
                  things = things.patch(i, Nil, 1),
                  agents = agents.updated(agent, still.copy(holding = thing :: body.holding))
                )
            }
          case Release =>
            body.holding match {
              case thing :: rest =>
                copy(
                  things = things :+ (thing -> body.location),
                  agents = agents.updated(agent, still.copy(holding = rest))
                )
              case Nil => copy(agents = agents.updated(agent, still))
            }
          case NoOp => copy(agents = agents.updated(agent, still))
        }
    }
}
