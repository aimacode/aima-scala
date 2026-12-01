package aima.core.learning.reinforcement

/** The 4 x 3 world of figure 17.1: the agent starts in (1, 1), the states (4, 3) and (4, 2) are terminal with
  * rewards +1 and -1, the other states have reward -0.04, and (2, 2) is an obstacle. Each action moves in the
  * intended direction with probability 0.8 and at right angles to it with probability 0.1 each; a move into the
  * obstacle or out of the grid leaves the agent where it is.
  *
  * Figure 17.1 (3rd edition; 17.1 in the 4th edition).
  *
  * @author Donato Meoli
  */
object FourByThreeWorld {

  final case class Cell(x: Int, y: Int)

  sealed trait Move
  object Move {
    case object Up    extends Move
    case object Down  extends Move
    case object Left  extends Move
    case object Right extends Move

    val all: List[Move] = List(Up, Down, Left, Right)
  }

  import Move._

  val cells: List[Cell] = for {
    x <- (1 to 4).toList
    y <- (1 to 3).toList
    if !(x == 2 && y == 2)
  } yield Cell(x, y)

  val terminals: Map[Cell, Double] = Map(Cell(4, 3) -> 1.0, Cell(4, 2) -> -1.0)

  def reward(c: Cell): Double = terminals.getOrElse(c, -0.04)

  def move(c: Cell, m: Move): Cell = {
    val to = m match {
      case Up    => Cell(c.x, c.y + 1)
      case Down  => Cell(c.x, c.y - 1)
      case Left  => Cell(c.x - 1, c.y)
      case Right => Cell(c.x + 1, c.y)
    }
    if (cells.contains(to)) to else c
  }

  def transition(c: Cell, m: Move): List[(Cell, Double)] =
    if (terminals.contains(c)) Nil
    else {
      val (side1, side2) = m match {
        case Up | Down    => (Left, Right)
        case Left | Right => (Up, Down)
      }
      List((move(c, m), 0.8), (move(c, side1), 0.1), (move(c, side2), 0.1))
    }

  val environment: RLEnvironment[Cell, Move] = RLEnvironment[Cell, Move](
    cells,
    Cell(1, 1),
    c => if (terminals.contains(c)) Nil else Move.all,
    transition,
    reward,
    terminals.contains
  )

  /** The optimal policy of figure 17.2, for the rewards -0.04 of the nonterminal states. */
  val optimalPolicy: Map[Cell, Move] = Map(
    Cell(1, 1) -> Up,
    Cell(1, 2) -> Up,
    Cell(1, 3) -> Right,
    Cell(2, 1) -> Left,
    Cell(2, 3) -> Right,
    Cell(3, 1) -> Left,
    Cell(3, 2) -> Up,
    Cell(3, 3) -> Right,
    Cell(4, 1) -> Left
  )

  /** The utilities of the states under the optimal policy, with discount 1, as in figure 17.3. */
  val utilities: Map[Cell, Double] = Map(
    Cell(1, 1) -> 0.705,
    Cell(1, 2) -> 0.762,
    Cell(1, 3) -> 0.812,
    Cell(2, 1) -> 0.655,
    Cell(2, 3) -> 0.868,
    Cell(3, 1) -> 0.611,
    Cell(3, 2) -> 0.660,
    Cell(3, 3) -> 0.918,
    Cell(4, 1) -> 0.388,
    Cell(4, 2) -> -1.0,
    Cell(4, 3) -> 1.0
  )
}
