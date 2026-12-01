package aima.core.exercises

import aima.core.agent.basic.{OnlineDFSAgent, OnlineDFSAgentState}
import aima.core.robotics.{GridMap, LocalizationMap, MonteCarloLocalization, Pose, Velocity}
import aima.core.search.api.OnlineSearchProblem
import aima.core.search.local.HillClimbing
import aima.core.search.problems.SlidingManipulators
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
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
    // the same distribution over the counts of the particles on each square, with their multinomial weights
    def byCounts(n: Int): Vector[Double] = {
      def factorial(k: Int): Double = (1 to k).foldLeft(1.0)(_ * _)
      val counts = for { a <- 0 to n; b <- 0 to n - a; c <- 0 to n - a - b } yield Vector(a, b, c, n - a - b - c)
      Vector.tabulate(4) { x =>
        counts.map { k =>
          val weight = factorial(n) / k.map(factorial).product / math.pow(4, n.toDouble)
          weight * k(x) * pz(x) / k.indices.map(i => k(i) * pz(i)).sum
        }.sum
      }
    }
    (1 to 6).forall(n => byCounts(n).zip(dists(n - 1)).forall { case (a, b) => math.abs(a - b) < 1e-12 }) must beTrue
    // as in the community answer: Q_N and KL(Q_N, P), KL(P, Q_N) for N = 2, 5, 10
    List(
      2  -> ((List(3681L, 3042L, 1639L, 1639L), 1293L, 1149L)),
      5  -> ((List(4886L, 3115L, 1000L, 1000L), 176L, 168L)),
      10 -> ((List(5328L, 3006L, 833L, 833L), 36L, 35L))
    ).forall {
      case (n, (row, klQP, klPQ)) =>
        val q = byCounts(n)
        q.toList.map(x => math.round(x * 10000)) == row && math.round(kl(q) * 10000) == klQP &&
        math.round(q.indices.map(i => posterior(i) * math.log(posterior(i) / q(i))).sum * 10000) == klPQ
    } must beTrue
  }

  // 25-Robotics/ex_5
  "ch25_ex5: the arm with a 60 cm base and two 40 cm links reaches a point in two ways, or one at full stretch" in {
    def forward(s: Double, e: Double): (Double, Double) =
      (40 * math.cos(s) + 40 * math.cos(s + e), 60 + 40 * math.sin(s) + 40 * math.sin(s + e))
    def inverse(x: Double, z: Double): List[(Double, Double)] = {
      val (rho, gamma) = (math.hypot(x, z - 60), math.atan2(z - 60, x))
      if (rho > 80) Nil
      else {
        // at full stretch, up to the rounding of the coordinates, the two elbows coincide
        val e = if (rho > 80 - 1e-9) 0.0 else 2 * math.acos(rho / 80)
        def r(v: Double): Double = math.round(v * 1e12) / 1e12
        List(e, -e).map(v => (r(gamma - v / 2), r(v))).distinct.sorted
      }
    }
    val random = new Random(5L)
    List.fill(200) {
      val (s, e)    = (random.nextDouble() * 2 * math.Pi - math.Pi, random.nextDouble() * 6 - 3)
      val (x, z)    = forward(s, e)
      val solutions = inverse(x, z)
      solutions.size == 2 && // as in the community answer: elbow up and elbow down
      solutions.forall { case (a, b) => val (fx, fz) = forward(a, b); math.abs(fx - x) < 1e-9 && math.abs(fz - z) < 1e-9 }
    }.forall(identity) must beTrue
    inverse(80 * math.cos(0.3), 60 + 80 * math.sin(0.3)).size must beEqualTo(1) // as in the community answer: rho = 80
    inverse(81, 60) must beEmpty
  }

  // 25-Robotics/ex_9
  "ch25_ex9: the two rotations of 60 and 85 degrees end at (0.674, 2.858), and the errors spread the end point" in {
    def finalPosition(phi1: Double, phi2: Double): (Double, Double) = {
      val (r1, r2) = (math.toRadians(phi1), math.toRadians(phi2))
      (math.cos(r1) + 2 * math.cos(r2), math.sin(r1) + 2 * math.sin(r2))
    }
    def r3(v: Double): Double = math.round(v * 1000) / 1000.0
    val (x, y) = finalPosition(60, 85)
    (r3(x), r3(y)) must beEqualTo((0.674, 2.858)) // as in the community answer
    val states = for { a <- -100 to 100; b <- -100 to 100 } yield {
      val phi2 = 85 + a / 10.0 + b / 10.0
      (finalPosition(60 + a / 10.0, phi2), phi2)
    }
    val (xs, ys, phis) = (states.map(_._1._1), states.map(_._1._2), states.map(_._2))
    (r3(xs.min), r3(xs.max)) must beEqualTo((-0.176, 1.488)) // as in the community answer
    (r3(ys.min), r3(ys.max)) must beEqualTo((2.579, 2.94)) // as in the community answer
    (math.round(phis.min), math.round(phis.max)) must beEqualTo((65L, 105L)) // as in the community answer
    List(finalPosition(50, 65), finalPosition(50, 85), finalPosition(70, 85), finalPosition(70, 105)).map(c => r3(c._2)) must
      beEqualTo(List(2.579, 2.758, 2.932, 2.872)) // as in the community answer
    // part (c): the mean of points of the unit circle lies inside it
    val random = new Random(9L)
    val thetas = List.fill(20000)(math.Pi / 2 + math.toRadians(10) * random.nextGaussian())
    math.hypot(thetas.map(math.cos).sum / thetas.size, thetas.map(math.sin).sum / thetas.size) must beLessThan(0.99)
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
    // as in the community answer: B stops just above A, at potential 94.25
    stuck must beEqualTo((-0.5, 2.5))
    plain.defaultPotential(stuck) must beCloseTo(94.25, 1e-9)
    plain.defaultPotential(start) must beCloseTo(196.04, 1e-9)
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

  // 25-Robotics/ex_10 (the controllers of the answer)
  "ch25_ex10: in the cup the memoryless greedy controller goes back and forth, while replanning on the map takes 10 steps" in {
    // as in the community answer: the cup of occupied cells, from (0, 2) to (4, 2)
    val cup   = Set((1, 1), (2, 1), (2, 2), (2, 3), (1, 3))
    val goal  = (4, 2)
    val moves = List((1, 0), (-1, 0), (0, 1), (0, -1))
    def inside(c: (Int, Int)): Boolean = c._1 >= 0 && c._1 < 5 && c._2 >= 0 && c._2 < 5
    def free(c: (Int, Int)): List[(Int, Int)] = moves.map { case (dr, dc) => (c._1 + dr, c._2 + dc) }.filter(n => inside(n) && !cup(n))
    def distance(c: (Int, Int)): Int = math.abs(c._1 - goal._1) + math.abs(c._2 - goal._2)
    // memoryless and deterministic: a free neighbor closer to the goal, else the first free one
    def greedy(c: (Int, Int)): (Int, Int) = free(c).find(n => distance(n) < distance(c)).getOrElse(free(c).head)
    Iterator.iterate((0, 2))(greedy).take(1001).contains(goal) must beFalse
    // the deliberate controller: plan by breadth-first search on the map, where the cells not yet sensed as occupied are
    // taken as free, take one step, sense, replan
    @scala.annotation.tailrec
    def deliberate(state: (Int, Int), occupied: Set[(Int, Int)], steps: Int): Option[Int] =
      if (state == goal) Some(steps)
      else {
        val known = occupied ++ moves.map { case (dr, dc) => (state._1 + dr, state._2 + dc) }.filter(n => inside(n) && cup(n))
        @scala.annotation.tailrec
        def bfs(frontier: List[(Int, Int)], parent: Map[(Int, Int), (Int, Int)]): Map[(Int, Int), (Int, Int)] = frontier match {
          case Nil => parent
          case c :: rest =>
            val next = moves.map { case (dr, dc) => (c._1 + dr, c._2 + dc) }
              .filter(n => inside(n) && !known(n) && !parent.contains(n) && n != state)
            bfs(rest ++ next, parent ++ next.map(_ -> c))
        }
        val parent = bfs(List(state), Map.empty)
        if (!parent.contains(goal)) None
        else {
          val first = Iterator.iterate(goal)(parent).find(c => parent(c) == state).get
          deliberate(first, known, steps + 1)
        }
      }
    deliberate((0, 2), Set.empty, 0) must beSome(10)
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
