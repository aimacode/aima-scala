package aima.core.mdp

/**
 * @author Donato Meoli
 */
sealed trait GridAction

object GridAction {
  case object Up    extends GridAction
  case object Down  extends GridAction
  case object Left  extends GridAction
  case object Right extends GridAction

  val all: List[GridAction] = List(Up, Down, Left, Right)
}

/** The 4 &times; 3 world of figure 17.1, with the cells as (column, row) from (1, 1) at the bottom left, the wall
  * at (2, 2) and the terminal states (4, 3) with reward +1 and (4, 2) with reward &minus;1. An action moves in the
  * intended direction with probability 0.8 and at right angles to it with probability 0.1 each, and a move into the
  * wall or out of the grid leaves the agent where it is.
  *
  * Every transition has the reward stepReward (&minus;0.04 in the book), plus +1 or &minus;1 if it enters a
  * terminal state. With &gamma; = 1 the utilities are those of figure 17.3, where the utility +1 or &minus;1 of a
  * terminal state is here the reward of the transition into it (and the utility of the terminal state is 0).
  */
final case class FourByThreeWorld(stepReward: Double = -0.04, gamma: Double = 1.0)
    extends MDP[(Int, Int), GridAction] {
  import GridAction._

  val terminals: Map[(Int, Int), Double] = Map((4, 3) -> 1.0, (4, 2) -> -1.0)

  val states: List[(Int, Int)] = for {
    x <- (1 to 4).toList
    y <- (1 to 3).toList
    if !(x == 2 && y == 2)
  } yield (x, y)

  val initialState: (Int, Int) = (1, 1)

  def actions(s: (Int, Int)): List[GridAction] = if (terminals.contains(s)) Nil else GridAction.all

  def transition(s: (Int, Int), a: GridAction): List[((Int, Int), Double)] =
    ((a, 0.8) :: rightAngles(a).map(d => (d, 0.1)))
      .map { case (d, p) => (move(s, d), p) }
      .groupMapReduce(_._1)(_._2)(_ + _)
      .toList

  private def rightAngles(a: GridAction): List[GridAction] = a match {
    case Up | Down    => List(Left, Right)
    case Left | Right => List(Up, Down)
  }

  private def move(s: (Int, Int), d: GridAction): (Int, Int) = {
    val (dx, dy) = d match {
      case Up    => (0, 1)
      case Down  => (0, -1)
      case Left  => (-1, 0)
      case Right => (1, 0)
    }
    val next = (s._1 + dx, s._2 + dy)
    if (states.contains(next)) next else s
  }

  def reward(s: (Int, Int), a: GridAction, sPrime: (Int, Int)): Double = stepReward + terminals.getOrElse(sPrime, 0.0)
}
