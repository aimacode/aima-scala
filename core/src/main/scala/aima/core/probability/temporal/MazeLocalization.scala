package aima.core.probability.temporal

/** How the robot of [[MazeLocalization]] moves. */
sealed trait MazePolicy

/** A move to a free neighbouring square chosen uniformly at random, as in section 15.3.2. */
case object RandomWalk extends MazePolicy

/** With probability bias a move to the free south or east neighbours, if there are any, otherwise a random move
  * (exercise 15.7 of the 3rd edition).
  */
final case class SouthEastBias(bias: Double) extends MazePolicy

/** Straight on as long as the square ahead is free, and a new heading chosen at random among the free ones at an
  * obstacle (exercise 15.8 of the 3rd edition): the state is then the square and the heading.
  */
case object BumpAndTurn extends MazePolicy

/** A state of the robot: its square (row, column) and, under [[BumpAndTurn]], its heading. */
final case class MazeState(cell: (Int, Int), heading: Option[Char])

/**
  * The localization of the vacuum robot of section 15.3.2 (3rd edition; 14.3.2 in the 4th edition) in a maze given as
  * rows of characters, where '#' is a wall and north is up. The sensor reports a wall bit for each of the headings N,
  * S, W and E, each wrong with probability epsilon, and the transition model is that of the policy of the robot; the
  * prior is uniform.
  *
  * @author Donato Meoli
  */
final case class MazeLocalization(maze: Vector[String]) {

  val headings: List[Char] = List('N', 'S', 'W', 'E')

  /** The free squares. */
  val cells: Vector[(Int, Int)] =
    for {
      r <- maze.indices.toVector
      c <- maze(r).indices.toVector
      if maze(r).charAt(c) != '#'
    } yield (r, c)

  /** The square next to cell in the direction of heading. */
  def move(cell: (Int, Int), heading: Char): (Int, Int) = heading match {
    case 'N' => (cell._1 - 1, cell._2)
    case 'S' => (cell._1 + 1, cell._2)
    case 'W' => (cell._1, cell._2 - 1)
    case _   => (cell._1, cell._2 + 1)
  }

  /** Is the square next to cell in the direction of heading free? */
  def isFree(cell: (Int, Int), heading: Char): Boolean = {
    val (r, c) = move(cell, heading)
    r >= 0 && r < maze.size && c >= 0 && c < maze(r).length && maze(r).charAt(c) != '#'
  }

  /** The states of the HMM of the policy. */
  def states(policy: MazePolicy): Vector[MazeState] = policy match {
    case BumpAndTurn => cells.flatMap(cell => headings.map(h => MazeState(cell, Some(h))))
    case _           => cells.map(MazeState(_, None))
  }

  /** The localization HMM of the robot that follows the policy; the evidence is the list of the wall bits N, S, W,
    * E, and the states are numbered as in [[states]].
    */
  def hmm(epsilon: Double, policy: MazePolicy): HiddenMarkovModel[List[Boolean]] = {
    val all   = states(policy)
    val index = all.zipWithIndex.toMap
    def moves(s: MazeState): List[(MazeState, Double)] = {
      val free = headings.filter(isFree(s.cell, _))
      policy match {
        case BumpAndTurn =>
          val heading = s.heading.filter(free.contains)
          heading.fold(free.map(h => (MazeState(move(s.cell, h), Some(h)), 1.0 / free.size))) { h =>
            List((MazeState(move(s.cell, h), Some(h)), 1.0))
          }
        case SouthEastBias(bias) if free.exists(h => h == 'S' || h == 'E') =>
          val southEast = free.filter(h => h == 'S' || h == 'E')
          free.map { h =>
            (MazeState(move(s.cell, h), None), (1 - bias) / free.size + (if (southEast.contains(h)) bias / southEast.size else 0.0))
          }
        case _ => free.map(h => (MazeState(move(s.cell, h), None), 1.0 / free.size))
      }
    }
    val transition = all.map { s =>
      val row = Array.fill(all.size)(0.0)
      moves(s).foreach { case (t, p) => row(index(t)) += p }
      row.toVector
    }
    val walls   = all.map(s => headings.map(h => !isFree(s.cell, h)))
    val symbols = List.fill(4)(List(true, false)).foldRight(List(List.empty[Boolean])) { (bits, rest) =>
      for {
        b <- bits
        r <- rest
      } yield b :: r
    }
    val sensor = symbols.map { bits =>
      bits -> walls.map { w =>
        val wrong = w.zip(bits).count { case (a, b) => a != b }
        math.pow(epsilon, wrong.toDouble) * math.pow(1 - epsilon, (4 - wrong).toDouble)
      }
    }.toMap
    HiddenMarkovModel(transition, sensor, Vector.fill(all.size)(1.0 / all.size))
  }
}
