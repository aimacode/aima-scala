package aima.core.environment.wumpus

import scala.util.Random

/**
  * A square of the wumpus cave, [x, y] with [1, 1] the lower-left corner.
  *
  * @author Donato Meoli
  */
final case class Room(x: Int, y: Int) {
  override def toString: String = s"[$x,$y]"
}

/**
  * The squares of a width &times; height cave.
  */
final case class Grid(width: Int, height: Int) {
  val rooms: List[Room] = (for {
    x <- 1 to width
    y <- 1 to height
  } yield Room(x, y)).toList

  def contains(r: Room): Boolean = r.x >= 1 && r.x <= width && r.y >= 1 && r.y <= height

  def adjacent(r: Room): List[Room] =
    List(Room(r.x - 1, r.y), Room(r.x + 1, r.y), Room(r.x, r.y - 1), Room(r.x, r.y + 1)).filter(contains)
}

sealed trait Orientation {
  def left: Orientation
  def right: Orientation
  def ahead(r: Room): Room
}
case object North extends Orientation {
  def left: Orientation    = West
  def right: Orientation   = East
  def ahead(r: Room): Room = Room(r.x, r.y + 1)
}
case object East extends Orientation {
  def left: Orientation    = North
  def right: Orientation   = South
  def ahead(r: Room): Room = Room(r.x + 1, r.y)
}
case object South extends Orientation {
  def left: Orientation    = East
  def right: Orientation   = West
  def ahead(r: Room): Room = Room(r.x, r.y - 1)
}
case object West extends Orientation {
  def left: Orientation    = South
  def right: Orientation   = North
  def ahead(r: Room): Room = Room(r.x - 1, r.y)
}

sealed trait WumpusAction
case object Forward   extends WumpusAction
case object TurnLeft  extends WumpusAction
case object TurnRight extends WumpusAction
case object Grab      extends WumpusAction
case object Shoot     extends WumpusAction
case object Climb     extends WumpusAction

final case class WumpusPercept(stench: Boolean, breeze: Boolean, glitter: Boolean, bump: Boolean, scream: Boolean)

/**
  * The content of a cave: where the wumpus, the pits and the gold are.
  */
final case class WumpusCave(grid: Grid, wumpus: Room, pits: Set[Room], gold: Room)

object WumpusCave {

  /** A random cave as in section 7.2: a pit in each square but [1,1] with the given probability, and the wumpus and
    * the gold in squares other than [1,1] chosen uniformly at random (the gold may share its square).
    */
  def random(grid: Grid, random: Random, pitProbability: Double = 0.2): WumpusCave = {
    val start = Room(1, 1)
    val pits  = grid.rooms.filter(r => r != start && random.nextDouble() < pitProbability).toSet
    def anywhere(): Room = Iterator.continually(grid.rooms(random.nextInt(grid.rooms.size))).filter(_ != start).next()
    val wumpus = anywhere()
    WumpusCave(grid, wumpus, pits, anywhere())
  }
}

/**
  * The state of the wumpus world of section 7.2: the cave, the agent and the outcome of its last action.
  */
final case class WumpusWorldState(
    cave: WumpusCave,
    agent: Room = Room(1, 1),
    orientation: Orientation = East,
    hasArrow: Boolean = true,
    hasGold: Boolean = false,
    wumpusAlive: Boolean = true,
    agentAlive: Boolean = true,
    climbedOut: Boolean = false,
    bump: Boolean = false,
    scream: Boolean = false
)

/**
  * The physics of the wumpus world (section 7.2): the percept in a state and the result of an action.
  *
  * @author Donato Meoli
  */
object WumpusWorld {

  def percept(s: WumpusWorldState): WumpusPercept = {
    val around = s.cave.grid.adjacent(s.agent)
    WumpusPercept(
      stench = s.agent == s.cave.wumpus || around.contains(s.cave.wumpus),
      breeze = around.exists(s.cave.pits.contains),
      glitter = !s.hasGold && s.agent == s.cave.gold,
      bump = s.bump,
      scream = s.scream
    )
  }

  def execute(s: WumpusWorldState, action: WumpusAction): WumpusWorldState = {
    val next = s.copy(bump = false, scream = false)
    action match {
      case Forward =>
        val ahead = s.orientation.ahead(s.agent)
        if (s.cave.grid.contains(ahead))
          next.copy(
            agent = ahead,
            agentAlive = !s.cave.pits.contains(ahead) && !(s.wumpusAlive && ahead == s.cave.wumpus)
          )
        else next.copy(bump = true)
      case TurnLeft  => next.copy(orientation = s.orientation.left)
      case TurnRight => next.copy(orientation = s.orientation.right)
      case Grab      => if (s.agent == s.cave.gold) next.copy(hasGold = true) else next
      case Shoot =>
        if (!s.hasArrow) next
        else {
          val hit = inLineOfFire(s.cave.grid, s.agent, s.orientation, Set(s.cave.wumpus))
          next.copy(hasArrow = false, wumpusAlive = s.wumpusAlive && !hit, scream = s.wumpusAlive && hit)
        }
      case Climb => if (s.agent == Room(1, 1)) next.copy(climbedOut = true) else next
    }
  }

  /** True if some of the targets is in a square ahead of the given one, in the given direction. */
  def inLineOfFire(grid: Grid, from: Room, facing: Orientation, targets: Set[Room]): Boolean =
    Iterator.iterate(facing.ahead(from))(facing.ahead).takeWhile(grid.contains).exists(targets.contains)
}
