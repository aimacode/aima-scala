package aima.core.exercises

import aima.core.robotics.{GridMap, LocalizationMap, MonteCarloLocalization, Pose, Velocity}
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
}
