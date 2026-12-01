package aima.core.robotics

import scala.annotation.tailrec
import scala.util.Random

/** A map for localization: it samples a pose from the prior P(X<sub>0</sub>) and casts the ray of the j-th range
  * sensor from a pose, returning the range the sensor would read without noise.
  *
  * @author Donato Meoli
  */
trait LocalizationMap[X] {
  def sample(random: Random): X
  def rayCast(sensor: Int, pose: X): Double
}

/**
  * <pre>
  * function MONTE-CARLO-LOCALIZATION(a, z, N, P(X'|X, v, &omega;), P(z|z*), map) returns a set of samples, S, for
  *       the next time step
  *   inputs: a, robot velocities v and &omega;
  *           z, a vector of M range scan data points
  *           P(X'|X, v, &omega;), motion model
  *           P(z|z*), a range sensor noise model
  *           map, a 2D map of the environment
  *   persistent: S, a vector of N samples
  *   local variables: W, a vector of N weights
  *                    S', a temporary vector of N samples
  *
  *   if S is empty then
  *     for i = 1 to N do   // initialization phase
  *       S[i] &larr; sample from P(X<sub>0</sub>)
  *   for i = 1 to N do   // update cycle
  *     S'[i] &larr; sample from P(X'|X = S[i], v, &omega;)
  *     W[i] &larr; 1
  *     for j = 1 to M do
  *       z* &larr; RAYCAST(j, X = S'[i], map)
  *       W[i] &larr; W[i] &middot; P(z<sub>j</sub>| z*)
  *   S &larr; WEIGHTED-SAMPLE-WITH-REPLACEMENT(N, S', W)
  *   return S
  * </pre>
  *
  * Figure 25.9 (3rd edition; 26.6 in the 4th edition).
  *
  * The persistent samples are passed in and returned, empty on the first call. The motion model samples the next
  * pose given the action, and the sensor model gives P(z<sub>j</sub> | z*). If every weight is 0 the new samples
  * are drawn uniformly from S'. [[GridMap]] gives a small discrete version of the robot of section 25.3 (26.4 in
  * the 4th edition), as aima-python does.
  */
object MonteCarloLocalization {

  def apply[X, A](
      a: A,
      z: Vector[Double],
      n: Int,
      motionModel: (X, A, Random) => X,
      sensorModel: (Double, Double) => Double,
      map: LocalizationMap[X],
      samples: Vector[X],
      random: Random
  ): Vector[X] = {
    val s = if (samples.isEmpty) Vector.fill(n)(map.sample(random)) else samples
    val sPrime = s.map(x => motionModel(x, a, random))
    val w = sPrime.map { x =>
      z.indices.foldLeft(1.0)((weight, j) => weight * sensorModel(z(j), map.rayCast(j, x)))
    }
    weightedSampleWithReplacement(n, sPrime, w, random)
  }

  /** N samples drawn with replacement, each with probability proportional to its weight. */
  def weightedSampleWithReplacement[X](n: Int, samples: Vector[X], weights: Vector[Double], random: Random)
      : Vector[X] = {
    val cumulative = weights.scanLeft(0.0)(_ + _).tail
    val total      = cumulative.lastOption.getOrElse(0.0)

    // the first index whose cumulative weight exceeds x
    @tailrec def search(x: Double, low: Int, high: Int): Int =
      if (low >= high) low
      else {
        val mid = (low + high) / 2
        if (cumulative(mid) > x) search(x, low, mid) else search(x, mid + 1, high)
      }

    if (samples.isEmpty) Vector.empty
    else if (total <= 0.0) Vector.fill(n)(samples(random.nextInt(samples.size)))
    else Vector.fill(n)(samples(math.min(search(random.nextDouble() * total, 0, samples.size - 1), samples.size - 1)))
  }
}

/** A pose on a grid: the row and column of the cell and the heading, 0 for north, 1 east, 2 south, 3 west. */
final case class Pose(row: Int, col: Int, heading: Int)

/** An action on the grid: turn by w quarter turns clockwise, then move v cells forward. */
final case class Velocity(v: Int, w: Int)

/** A discrete 2D map of cells, each free ('.') or an obstacle (any other character), with 4 range sensors
  * pointing forward, to the right, backward and to the left of the robot. A sensor reads the number of free cells
  * in its direction before an obstacle or the edge of the map.
  */
final case class GridMap(cells: Vector[String]) extends LocalizationMap[Pose] {

  private val directions = Vector((-1, 0), (0, 1), (1, 0), (0, -1))

  def isFree(row: Int, col: Int): Boolean =
    row >= 0 && row < cells.size && col >= 0 && col < cells(row).length && cells(row)(col) == '.'

  val freeCells: Vector[(Int, Int)] = for {
    row <- cells.indices.toVector
    col <- cells(row).indices.toVector
    if isFree(row, col)
  } yield (row, col)

  def sample(random: Random): Pose = {
    val (row, col) = freeCells(random.nextInt(freeCells.size))
    Pose(row, col, random.nextInt(4))
  }

  def rayCast(sensor: Int, pose: Pose): Double = {
    val (dr, dc) = directions((pose.heading + sensor) % 4)

    @tailrec def count(n: Int): Int =
      if (isFree(pose.row + dr * (n + 1), pose.col + dc * (n + 1))) count(n + 1) else n

    count(0).toDouble
  }

  /** The motion model: the robot turns, then fails to move with probability noise, or else moves forward v cells,
    * stopping in front of an obstacle.
    */
  def motionModel(noise: Double): (Pose, Velocity, Random) => Pose = { (pose, a, random) =>
    val turned = pose.copy(heading = ((pose.heading + a.w) % 4 + 4) % 4)
    if (random.nextDouble() < noise) turned
    else {
      val (dr, dc) = directions(turned.heading)
      (1 to a.v).foldLeft(turned) { (p, _) =>
        if (isFree(p.row + dr, p.col + dc)) p.copy(row = p.row + dr, col = p.col + dc) else p
      }
    }
  }

  /** A range sensor noise model: a Gaussian of the difference between the reading and the true range, scaled to 1
    * when they agree (MONTE-CARLO-LOCALIZATION needs the weights only up to a constant factor).
    */
  def sensorModel(sigma: Double): (Double, Double) => Double = { (z, zStar) =>
    val d = (z - zStar) / sigma
    math.exp(-0.5 * d * d)
  }
}
