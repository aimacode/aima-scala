package aima.core.exercises

import aima.core.mdp.GridAction.{Right, Up}
import aima.core.mdp.{FourByThreeWorld, GridAction, MDP, PolicyIteration, ValueIteration}
import aima.core.multiagent.StrategicGames
import aima.core.multiagent.StrategicGames.Payoff
import org.specs2.mutable.Specification

import scala.annotation.tailrec
import scala.util.Random

/**
 * Tests of the exercises of chapter 17 (Making Complex Decisions) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises17Spec extends Specification {
  import Exercises17Spec._

  // 17-Making-Complex-Decision/ex_1
  "ch17_ex1: the distribution after Up, Up, Right, Right, Right matches a simulation" in {
    val world  = FourByThreeWorld()
    val plan   = List[GridAction](Up, Up, Right, Right, Right)
    val exact  = propagate(world, plan)
    val random = new Random(171L)
    val sampled = frequencies(List.fill(20000)(simulate(world, plan, random)))
    exact.values.sum must beCloseTo(1.0, 1e-9)
    world.states.forall(s => math.abs(exact.getOrElse(s, 0.0) - sampled.getOrElse(s, 0.0)) < 0.015) must beTrue
  }

  // 17-Making-Complex-Decision/ex_2
  "ch17_ex2: the distribution after Right, Right, Right, Up, Up matches a simulation" in {
    val world  = FourByThreeWorld()
    val plan   = List[GridAction](Right, Right, Right, Up, Up)
    val exact  = propagate(world, plan)
    val random = new Random(172L)
    val sampled = frequencies(List.fill(20000)(simulate(world, plan, random)))
    exact.values.sum must beCloseTo(1.0, 1e-9)
    world.states.forall(s => math.abs(exact.getOrElse(s, 0.0) - sampled.getOrElse(s, 0.0)) < 0.015) must beTrue
  }

  // 17-Making-Complex-Decision/ex_3
  "ch17_ex3: with a positive living reward the occupancy of the optimal policy is a stationary distribution" in {
    val world  = FourByThreeWorld(stepReward = 0.5, gamma = 0.9)
    val policy = MDP.bestPolicy(world, ValueIteration(world, 1e-6))
    // the policy keeps away from the terminal states
    world.states.filterNot(world.isTerminal).forall { s =>
      world.transition(s, policy(s)).forall { case (next, p) => p == 0.0 || !world.isTerminal(next) }
    } must beTrue
    def step(d: Map[(Int, Int), Double]): Map[(Int, Int), Double] =
      d.toList
        .flatMap { case (s, p) => world.transition(s, policy(s)).map { case (next, q) => (next, p * q) } }
        .groupMapReduce(_._1)(_._2)(_ + _)
    val nonterminal = world.states.filterNot(world.isTerminal)
    val start       = nonterminal.map(s => s -> 1.0 / nonterminal.size).toMap
    // the lazy chain (I + P) / 2 has the stationary distributions of P and converges to one of them
    val occupancy = (1 to 2000).foldLeft(start) { (d, _) =>
      val next = step(d)
      (d.keySet ++ next.keySet).map(s => s -> (d.getOrElse(s, 0.0) + next.getOrElse(s, 0.0)) / 2).toMap
    }
    val after = step(occupancy)
    occupancy.values.sum must beCloseTo(1.0, 1e-9)
    occupancy.values.forall(_ >= 0.0) must beTrue
    occupancy.forall { case (s, p) => math.abs(after.getOrElse(s, 0.0) - p) < 1e-6 } must beTrue
  }

  // 17-Making-Complex-Decision/ex_7
  "ch17_ex7: the optimal policy of the 4x3 world changes only at the thresholds of the living reward" in {
    def policy(r: Double): Map[(Int, Int), GridAction] = {
      val world = FourByThreeWorld(stepReward = r)
      MDP.bestPolicy(world, ValueIteration(world, 1e-9))
    }
    val grid     = (0 to 20).map(i => -2.0 + i * 0.098).toList
    val policies = grid.map(policy)
    val changes = grid.zip(grid.drop(1)).zip(policies.zip(policies.drop(1))).collect {
      case ((r1, r2), (p1, p2)) if p1 != p2 => (r1, r2)
    }
    // bisection between two rewards whose policies differ
    @tailrec def threshold(low: Double, high: Double): Double =
      if (high - low < 1e-3) (low + high) / 2
      else {
        val mid = (low + high) / 2
        if (policy(mid) == policy(low)) threshold(mid, high) else threshold(low, mid)
      }
    val thresholds = changes.map { case (r1, r2) => threshold(r1, r2) }
    thresholds.size must beGreaterThanOrEqualTo(2)
    thresholds.forall(t => policy(t - 1e-3) != policy(t + 1e-3)) must beTrue
    // between two consecutive thresholds the policy stays the same
    (grid.head :: thresholds).zip(thresholds :+ grid.last).forall {
      case (low, high) =>
        val inside = (1 to 3).map(i => low + (high - low) * i / 4.0).map(policy)
        inside.distinct.size == 1
    } must beTrue
  }

  // 17-Making-Complex-Decision/ex_10
  "ch17_ex10: value iteration and policy iteration agree on the 3x3 world for every r" in {
    List(-100.0, -3.0, 0.0, 3.0).forall { r =>
      val world  = new ThreeByThree(r)
      val u      = ValueIteration(world, 1e-6)
      val greedy = MDP.bestPolicy(world, u)
      val pi     = PolicyIteration(world, new Random(10L), k = 2000)
      world.states.filterNot(world.isTerminal).forall { s =>
        val best = MDP.qValue(world, s, greedy(s), u)
        math.abs(MDP.qValue(world, s, pi(s), u) - best) < 1e-3
      }
    } must beTrue
  }

  // 17-Making-Complex-Decision/ex_11
  "ch17_ex11: in the 101x3 world Up is better for small discounts and Down for large ones" in {
    def utilities(gamma: Double): (Double, Double) = {
      val world = new HundredOneByThree(gamma)
      val u     = ValueIteration(world, 1e-9)
      (MDP.qValue(world, "start", "Up", u), MDP.qValue(world, "start", "Down", u))
    }
    def sum(gamma: Double): Double = (1 to 100).map(k => math.pow(gamma, k.toDouble)).sum
    List(0.5, 0.9, 0.98, 0.99).forall { gamma =>
      val (up, down) = utilities(gamma)
      math.abs(up - (50 - sum(gamma))) < 1e-6 && math.abs(down - (-50 + sum(gamma))) < 1e-6
    } must beTrue
    @tailrec def switch(low: Double, high: Double): Double =
      if (high - low < 1e-6) (low + high) / 2
      else {
        val mid = (low + high) / 2
        if (sum(mid) < 50) switch(mid, high) else switch(low, mid)
      }
    val gammaStar = switch(0.5, 0.999)
    val (upBefore, downBefore) = utilities(gammaStar - 1e-3)
    val (upAfter, downAfter)   = utilities(gammaStar + 1e-3)
    upBefore must beGreaterThan(downBefore)
    upAfter must beLessThan(downAfter)
  }

  // 17-Making-Complex-Decision/ex_12
  "ch17_ex12: policy iteration from b in both states and value iteration find b in state 1 and a in state 2" in {
    val undiscounted = new ThreeStates(1.0)
    val evaluated    = PolicyIteration.policyEvaluation(Map(1 -> "b", 2 -> "b"), Map(1 -> 0.0, 2 -> 0.0, 3 -> 0.0), undiscounted, 2000)
    evaluated(1) must beCloseTo(-10.0, 1e-3)
    evaluated(2) must beCloseTo(-20.0, 1e-3)
    MDP.bestPolicy(undiscounted, evaluated) must beEqualTo(Map(1 -> "b", 2 -> "a"))
    val discounted = new ThreeStates(0.999)
    val u          = ValueIteration(discounted, 1e-6)
    MDP.bestPolicy(discounted, u) must beEqualTo(Map(1 -> "b", 2 -> "a"))
    u(1) must beCloseTo(-10.0, 0.2)
    u(2) must beCloseTo(-12.5, 0.2)
  }

  // 17-Making-Complex-Decision/ex_13
  "ch17_ex13: the average reward of the optimal policy over simulated runs approaches its utility" in {
    val world  = FourByThreeWorld()
    val u      = ValueIteration(world, 1e-9)
    val policy = MDP.bestPolicy(world, u)
    val random = new Random(13L)
    world.states.filterNot(world.isTerminal).forall { s =>
      val rewards = List.fill(1500)(totalReward(world, policy, s, random))
      math.abs(rewards.sum / rewards.size - u(s)) < 0.05
    } must beTrue
  }

  // 17-Making-Complex-Decision/ex_18
  "ch17_ex18: strictly dominant strategies form a Nash equilibrium, and coordination has equilibria without them" in {
    val random = new Random(18L)
    List.fill(200) {
      val p1 = Vector.fill(3, 3)(random.nextInt(10).toDouble)
      val p2 = Vector.fill(3, 3)(random.nextInt(10).toDouble)
      val dominant = for {
        i <- StrategicGames.dominantStrategy(p1)
        j <- StrategicGames.dominantStrategy(p2.transpose)
      } yield (i, j)
      dominant.forall(StrategicGames.pureNashEquilibria(p1, p2).contains)
    }.forall(identity) must beTrue
    val coordination: Payoff = Vector(Vector(2.0, 0.0), Vector(0.0, 1.0))
    StrategicGames.pureNashEquilibria(coordination, coordination) must beEqualTo(List((0, 0), (1, 1)))
    StrategicGames.dominantStrategy(coordination) must beNone
  }

  // 17-Making-Complex-Decision/ex_19
  "ch17_ex19: the mixed strategy of rock-paper-scissors-fire-water guarantees the value 0" in {
    // rock, paper, scissors, fire, water
    val beats = Set((0, 2), (0, 4), (1, 0), (1, 4), (2, 1), (2, 4), (3, 0), (3, 1), (3, 2), (4, 3))
    val payoff: Payoff =
      Vector.tabulate(5, 5)((i, j) => if (beats((i, j))) 1.0 else if (beats((j, i))) -1.0 else 0.0)
    val solution = StrategicGames.solveZeroSumGame(payoff)
    solution.value must beCloseTo(0.0, 1e-6)
    guarantees(payoff, solution.rowStrategy, solution.value) must beTrue
  }

  // 17-Making-Complex-Decision/ex_20
  "ch17_ex20: the mixed strategies of three-finger Morra guarantee the value of the game" in {
    // the even player wins the total number of fingers when it is even, the odd player when it is odd
    val payoff: Payoff = Vector.tabulate(3, 3) { (i, j) =>
      val total = i + j + 2
      if (total % 2 == 0) total.toDouble else -total.toDouble
    }
    val solution = StrategicGames.solveZeroSumGame(payoff)
    guarantees(payoff, solution.rowStrategy, solution.value) must beTrue
    // the column strategy holds the even player to the same value
    val columnPayoff = payoff.transpose.map(_.map(-_))
    guarantees(columnPayoff, solution.columnStrategy, -solution.value) must beTrue
  }

  // 17-Making-Complex-Decision/ex_22
  "ch17_ex22: the pure Nash equilibrium of the Fed and the politicians survives iterated dominance" in {
    // rows: politicians contract, do nothing, expand; columns: the Fed contracts, does nothing, expands
    val politicians: Payoff = Vector(Vector(1.0, 4.0, 6.0), Vector(2.0, 5.0, 9.0), Vector(3.0, 7.0, 8.0))
    val fed: Payoff         = Vector(Vector(7.0, 9.0, 6.0), Vector(8.0, 5.0, 4.0), Vector(3.0, 2.0, 1.0))
    val equilibria          = StrategicGames.pureNashEquilibria(politicians, fed)
    equilibria.forall {
      case (i, j) =>
        politicians.indices.forall(k => politicians(k)(j) <= politicians(i)(j)) &&
          fed(i).indices.forall(k => fed(i)(k) <= fed(i)(j))
    } must beTrue
    equilibria must beEqualTo(List((2, 0)))
    StrategicGames.iteratedDominance(politicians, fed) must beEqualTo((List(2), List(0)))
  }
}

object Exercises17Spec {

  /** The exact distribution of the states after the actions, the terminal states absorbing. */
  def propagate[S, A](mdp: MDP[S, A], plan: List[A]): Map[S, Double] =
    plan.foldLeft(Map(mdp.initialState -> 1.0)) { (d, a) =>
      d.toList
        .flatMap {
          case (s, p) => if (mdp.isTerminal(s)) List((s, p)) else mdp.transition(s, a).map { case (n, q) => (n, p * q) }
        }
        .groupMapReduce(_._1)(_._2)(_ + _)
    }

  def sample[S](outcomes: List[(S, Double)], random: Random): S = {
    val r = random.nextDouble()
    @tailrec def pick(rest: List[(S, Double)], cumulative: Double): S = rest match {
      case (s, p) :: tail if tail.nonEmpty => if (r < cumulative + p) s else pick(tail, cumulative + p)
      case (s, _) :: _                     => s
      case Nil                             => throw new IllegalArgumentException("no outcome")
    }
    pick(outcomes, 0.0)
  }

  def simulate[S, A](mdp: MDP[S, A], plan: List[A], random: Random): S =
    plan.foldLeft(mdp.initialState)((s, a) => if (mdp.isTerminal(s)) s else sample(mdp.transition(s, a), random))

  def frequencies[S](states: List[S]): Map[S, Double] =
    states.groupMapReduce(identity)(_ => 1.0)(_ + _).map { case (s, n) => s -> n / states.size }

  /** The undiscounted sum of the rewards of a run of the policy from s to a terminal state. */
  def totalReward[S, A](mdp: MDP[S, A], policy: Map[S, A], s: S, random: Random): Double = {
    @tailrec def loop(current: S, total: Double): Double =
      if (mdp.isTerminal(current)) total
      else {
        val next = sample(mdp.transition(current, policy(current)), random)
        loop(next, total + mdp.reward(current, policy(current), next))
      }
    loop(s, 0.0)
  }

  /** Whether the mixed strategy of the row player earns at least the value against every pure reply. */
  def guarantees(payoff: Payoff, strategy: Vector[Double], value: Double): Boolean =
    payoff.head.indices.forall(j => payoff.indices.map(i => strategy(i) * payoff(i)(j)).sum >= value - 1e-6) &&
      math.abs(strategy.sum - 1.0) < 1e-6 && strategy.forall(_ >= -1e-9)

  private val moves: Map[String, (Int, Int)] = Map("Up" -> ((0, 1)), "Down" -> ((0, -1)), "Left" -> ((-1, 0)), "Right" -> ((1, 0)))

  /**
   * The 3x3 world of exercise 17.10: reward r in the upper left square, +10 in the upper right one, which is
   * terminal, and -1 elsewhere, with the transition model of the 4x3 world; the reward of a state is received when
   * leaving it, and the one of the terminal state when entering it.
   */
  final class ThreeByThree(r: Double) extends MDP[(Int, Int), String] {
    val states: List[(Int, Int)]                = for { x <- (1 to 3).toList; y <- (1 to 3).toList } yield (x, y)
    val initialState: (Int, Int)                = (1, 1)
    val gamma: Double                           = 0.99
    def actions(s: (Int, Int)): List[String]    = if (s == ((3, 3))) Nil else List("Up", "Down", "Left", "Right")
    private def go(s: (Int, Int), a: String): (Int, Int) = {
      val next = (s._1 + moves(a)._1, s._2 + moves(a)._2)
      if (states.contains(next)) next else s
    }
    private def sides(a: String): List[String] = if (a == "Up" || a == "Down") List("Left", "Right") else List("Up", "Down")
    def transition(s: (Int, Int), a: String): List[((Int, Int), Double)] =
      ((a, 0.8) :: sides(a).map(d => (d, 0.1))).map { case (d, p) => (go(s, d), p) }.groupMapReduce(_._1)(_._2)(_ + _).toList
    def stateReward(s: (Int, Int)): Double = if (s == ((1, 3))) r else if (s == ((3, 3))) 10.0 else -1.0
    def reward(s: (Int, Int), a: String, sPrime: (Int, Int)): Double =
      stateReward(s) + (if (sPrime == ((3, 3))) stateReward(sPrime) else 0.0)
  }

  /**
   * The 101x3 world of exercise 17.11: from the start, Up leads to a row of rewards +50, -1, ..., -1 and Down to
   * one of -50, +1, ..., +1, each of 101 squares, then to a terminal state; the reward of a square is received when
   * entering it.
   */
  final class HundredOneByThree(val gamma: Double) extends MDP[String, String] {
    val states: List[String] = "start" :: "end" :: (1 to 101).toList.flatMap(i => List(s"up$i", s"down$i"))
    val initialState: String = "start"
    def actions(s: String): List[String] =
      if (s == "start") List("Up", "Down") else if (s == "end") Nil else List("Right")
    def transition(s: String, a: String): List[(String, Double)] = s match {
      case "start"                         => List((if (a == "Up") "up1" else "down1", 1.0))
      case "up101" | "down101"             => List(("end", 1.0))
      case row if row.startsWith("up")     => List((s"up${row.drop(2).toInt + 1}", 1.0))
      case row                             => List((s"down${row.drop(4).toInt + 1}", 1.0))
    }
    def reward(s: String, a: String, sPrime: String): Double = sPrime match {
      case "up1"                         => 50.0
      case "down1"                       => -50.0
      case "end"                         => 0.0
      case next if next.startsWith("up") => -1.0
      case _                             => 1.0
    }
  }

  /** The three-state MDP of exercise 17.12; the reward of a state is received when leaving it. */
  final class ThreeStates(val gamma: Double) extends MDP[Int, String] {
    val states: List[Int]                 = List(1, 2, 3)
    val initialState: Int                 = 1
    def actions(s: Int): List[String]     = if (s == 3) Nil else List("a", "b")
    def transition(s: Int, a: String): List[(Int, Double)] =
      if (a == "a") List((3 - s, 0.8), (s, 0.2)) else List((3, 0.1), (s, 0.9))
    def reward(s: Int, a: String, sPrime: Int): Double = if (s == 1) -1.0 else -2.0
  }
}
