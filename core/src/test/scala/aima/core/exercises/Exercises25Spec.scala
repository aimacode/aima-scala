package aima.core.exercises

import aima.core.agent.basic.{OnlineDFSAgent, OnlineDFSAgentState}
import aima.core.robotics.{GridMap, LocalizationMap, MonteCarloLocalization, Pose, Velocity}
import aima.core.search.api.OnlineSearchProblem
import aima.core.search.local.HillClimbing
import aima.core.search.problems.SlidingManipulators
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * Tests of the exercises of chapter 25 (Robotics) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises25Spec extends Specification {

  // 25-Robotics/ex_2
  "ch25_ex2: Monte Carlo localization concentrates the particles near the true pose after a few moves" in {
    val grid = GridMap(
      Vector(
        "............",
        ".#..##...#..",
        ".#......##..",
        "....#.......",
        "##.....#..#.",
        "......#....."
      )
    )
    val random = new Random(252L)
    val motion = grid.motionModel(0.1)
    val sensor = grid.sensorModel(0.5)
    def scan(pose: Pose): Vector[Double] = Vector.tabulate(4)(j => grid.rayCast(j, pose))
    val exact = grid.motionModel(0.0)
    val moves = List(Velocity(0, 0), Velocity(1, 0), Velocity(1, 0), Velocity(0, 1), Velocity(1, 0), Velocity(1, 0))
    val (truth, particles) = moves.foldLeft((Pose(3, 1, 1), Vector.empty[Pose])) {
      case ((pose, samples), a) =>
        val next = exact(pose, a, random)
        (next, MonteCarloLocalization[Pose, Velocity](a, scan(next), 1000, motion, sensor, grid, samples, random))
    }
    val near = particles.count(p => p.heading == truth.heading && math.abs(p.row - truth.row) + math.abs(p.col - truth.col) <= 1)
    near must beGreaterThan(500)
  }

  // 25-Robotics/ex_1
  "ch25_ex1: one particle resampled by MCL is biased for finite N and tends to the posterior" in {
    // a corridor of 4 squares; the sensor reads true with probability pz of the square of the robot, which stays
    val pz        = Vector(0.8, 0.4, 0.1, 0.1)
    val posterior = pz.map(_ / pz.sum)
    def kl(p: Vector[Double]): Double = p.indices.map(i => if (p(i) > 0) p(i) * math.log(p(i) / posterior(i)) else 0.0).sum
    // the exact distribution of one particle resampled from N uniform samples weighted by the reading
    def exact(n: Int): Vector[Double] = {
      val samples = (1 to n).foldLeft(List(List.empty[Int]))((acc, _) => for { s <- acc; x <- (0 until 4).toList } yield x :: s)
      Vector.tabulate(4) { x =>
        samples.map(s => s.count(_ == x) * pz(x) / s.map(pz).sum / math.pow(4, n.toDouble)).sum
      }
    }
    val dists = (1 to 6).map(exact)
    dists.head.forall(p => math.abs(p - 0.25) < 1e-12) must beTrue
    dists.forall(d => math.abs(d.sum - 1) < 1e-12) must beTrue
    dists.zip(dists.drop(1)).forall { case (d1, d2) => kl(d2) < kl(d1) } must beTrue
    kl(dists.last) must beGreaterThan(0.0)
    val corridor = new LocalizationMap[Int] {
      def sample(random: Random): Int           = random.nextInt(4)
      def rayCast(sensor: Int, pose: Int): Double = pose.toDouble
    }
    val random = new Random(251L)
    val runs   = 4000
    val counts = List.fill(runs) {
      MonteCarloLocalization[Int, Int](0, Vector(1.0), 2, (x, _, _) => x, (_, ray) => pz(ray.toInt), corridor, Vector.empty, random).head
    }.groupMapReduce(identity)(_ => 1)(_ + _)
    (0 until 4).forall(x => math.abs(counts.getOrElse(x, 0) / runs.toDouble - dists(1)(x)) < 0.03) must beTrue
  }

  // 25-Robotics/ex_4
  "ch25_ex4: hill climbing on the potential field gets stuck with B above A, and a term moving A aside solves it" in {
    val (start, goal) = ((-0.5, 7.0), (-0.5, -7.0))
    val plain         = SlidingManipulators(start, goal)
    // rewards A for leaving the path of B (|x| >= 2.5) while B has not gone past A
    def outOfTheWay(state: (Double, Double)): Double =
      plain.defaultPotential(state) + (if (state._2 > -2) 10.0 * math.max(0.0, 2.5 - math.abs(state._1)) else 0.0)
    val helped = plain.copy(potential = Some(outOfTheWay _))
    val stuck  = HillClimbing(plain.value)(plain)
    (stuck != goal && stuck._2 > 2) must beTrue // B stops above A
    plain.actions(stuck).forall(a => plain.value(plain.result(stuck, a)) < plain.value(stuck)) must beTrue
    HillClimbing(helped.value)(helped) must_== goal
  }

  // 25-Robotics/ex_7
  "ch25_ex7: the Voronoi graph of a grid holds the free cells as near to two obstacles as to the nearest one" in {
    import Exercises25Parity._
    val random = new Random(257L)
    List.fill(10)(Vector.fill(9, 9)(random.nextDouble() < 0.15)).forall { grid =>
      val labels = components(grid)
      labels.values.toSet.size < 2 || {
        val cells = voronoi(grid)
        (for { r <- 0 until 9; c <- 0 until 9 if !grid(r)(c) } yield {
          val nearest = labels.toList.groupMapReduce(_._2) { case ((or, oc), _) => math.abs(or - r) + math.abs(oc - c) }((p, q) => math.min(p, q))
          val best    = nearest.values.toList.sorted
          cells.contains((r, c)) == (best.size > 1 && best.head == best(1))
        }).forall(b => b)
      }
    } must beTrue
  }

  // 25-Robotics/ex_10
  "ch25_ex10: online depth-first search reaches the goal of unknown mazes within two steps per direction of a passage" in {
    import Exercises04Partial.pointEqv
    import Exercises25Parity.reachable
    val random = new Random(2510L)
    val moves  = List((1, 0), (-1, 0), (0, 1), (0, -1))
    val mazes = Iterator
      .continually(Vector.tabulate(8, 8)((r, c) => !((r, c) == ((0, 0)) || (r, c) == ((7, 7))) && random.nextDouble() < 0.3))
      .filter(grid => reachable(grid, (0, 0)).contains((7, 7)))
      .take(10)
      .toList
    mazes.forall { grid =>
      val free = reachable(grid, (0, 0))
      val problem = new OnlineSearchProblem[(Int, Int), (Int, Int)] {
        def actions(s: (Int, Int)): List[(Int, Int)] =
          moves.filter { case (dr, dc) => free.contains((s._1 + dr, s._2 + dc)) }
        def isGoalState(s: (Int, Int)): Boolean                          = s == ((7, 7))
        def stepCost(s: (Int, Int), a: (Int, Int), sPrime: (Int, Int)): Double = 1.0
      }
      val agent = new OnlineDFSAgent[(Int, Int), (Int, Int), (Int, Int)](identity, problem, (0, 0))
      @scala.annotation.tailrec
      def walk(state: (Int, Int), agentState: OnlineDFSAgentState[(Int, Int), (Int, Int)], steps: Int): (Int, Int) =
        if (steps >= 8 * free.size) state
        else
          agent.agentFunction(state, agentState) match {
            case ((0, 0), _) => state
            case (a, next)   => walk((state._1 + a._1, state._2 + a._2), next, steps + 1)
          }
      walk((0, 0), OnlineDFSAgentState[(Int, Int), (Int, Int)], 0) == ((7, 7))
    } must beTrue
  }
}

/** The obstacles, the Voronoi cells and the reachable cells of grids, for chapter 25. */
object Exercises25Parity {

  private val around = List((1, 0), (-1, 0), (0, 1), (0, -1))

  /** The label of the obstacle each obstacle cell belongs to. */
  def components(grid: Vector[Vector[Boolean]]): Map[(Int, Int), Int] = {
    val labels = scala.collection.mutable.Map.empty[(Int, Int), Int]
    var k      = 0
    for (r <- grid.indices; c <- grid(r).indices if grid(r)(c) && !labels.contains((r, c))) {
      k += 1
      labels((r, c)) = k
      val frontier = scala.collection.mutable.Stack((r, c))
      while (frontier.nonEmpty) {
        val (fr, fc) = frontier.pop()
        for ((dr, dc) <- around) {
          val (nr, nc) = (fr + dr, fc + dc)
          if (nr >= 0 && nr < grid.size && nc >= 0 && nc < grid(nr).size && grid(nr)(nc) && !labels.contains((nr, nc))) {
            labels((nr, nc)) = k
            frontier.push((nr, nc))
            ()
          }
        }
      }
    }
    labels.toMap
  }

  /** The free cells as far, in grid steps, from two different obstacles as from the nearest one: a wavefront from
    * every obstacle cell, labeled by its obstacle.
    */
  def voronoi(grid: Vector[Vector[Boolean]]): Set[(Int, Int)] = {
    val labels   = components(grid)
    val dist     = scala.collection.mutable.Map.empty[(Int, Int), Int]
    val owner    = scala.collection.mutable.Map.empty[(Int, Int), Set[Int]]
    val frontier = scala.collection.mutable.Queue.empty[(Int, Int)]
    labels.foreach {
      case (cell, k) =>
        dist(cell) = 0
        owner(cell) = Set(k)
        frontier.enqueue(cell)
        ()
    }
    while (frontier.nonEmpty) {
      val (r, c) = frontier.dequeue()
      for ((dr, dc) <- around) {
        val n = (r + dr, c + dc)
        if (n._1 >= 0 && n._1 < grid.size && n._2 >= 0 && n._2 < grid.head.size) {
          if (!dist.contains(n)) {
            dist(n) = dist((r, c)) + 1
            owner(n) = owner((r, c))
            frontier.enqueue(n)
            ()
          } else if (dist(n) == dist((r, c)) + 1) owner(n) = owner(n) ++ owner((r, c))
        }
      }
    }
    owner.toList.collect { case ((r, c), ks) if !grid(r)(c) && ks.size > 1 => (r, c) }.toSet
  }

  def reachable(grid: Vector[Vector[Boolean]], start: (Int, Int)): Set[(Int, Int)] = {
    @scala.annotation.tailrec
    def loop(frontier: List[(Int, Int)], seen: Set[(Int, Int)]): Set[(Int, Int)] = frontier match {
      case Nil => seen
      case (r, c) :: rest =>
        val next = around.map { case (dr, dc) => (r + dr, c + dc) }.filter {
          case (nr, nc) => nr >= 0 && nr < grid.size && nc >= 0 && nc < grid.head.size && !grid(nr)(nc) && !seen.contains((nr, nc))
        }
        loop(rest ++ next, seen ++ next)
    }
    loop(List(start), Set(start))
  }
}
