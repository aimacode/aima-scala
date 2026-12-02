package aima.core.exercises

import aima.core.mdp.GridAction.{Right, Up}
import aima.core.mdp.{
  AlphaPlan,
  DecisionProcess,
  DynamicDecisionNetwork,
  FourByThreeWorld,
  GridAction,
  MDP,
  PlanStep,
  POMDP,
  POMDPValueIteration,
  PolicyIteration,
  ValueIteration
}
import aima.core.multiagent.StrategicGames
import aima.core.multiagent.StrategicGames.Payoff
import org.specs2.mutable.Specification

import scala.annotation.tailrec
import scala.math.Ordering.Double.TotalOrdering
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
    // straight up and right (0.8^5) or around the bottom by four slips and a final move
    exact((4, 3)) must beCloseTo(math.pow(0.8, 5) + math.pow(0.1, 4) * 0.8, 1e-12)
    // as in the community answer, in the (column, row) coordinates of the book, from (1,1)
    world.states.map(s => s -> math.round(exact.getOrElse(s, 0.0) * 1e5)).toMap must beEqualTo(
      Map((1, 1) -> 2462L, (1, 2) -> 18054L, (1, 3) -> 2524L, (2, 1) -> 2824L, (2, 3) -> 6224L, (3, 1) -> 2627L,
        (3, 2) -> 4443L, (3, 3) -> 17994L, (4, 1) -> 8672L, (4, 2) -> 1400L, (4, 3) -> 32776L)
    )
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
    // as in the community answer, in the coordinates of the book
    val expected = Map((1, 1) -> 0.00854, (1, 2) -> 0.01076, (1, 3) -> 0.0826, (2, 1) -> 0.06883, (2, 3) -> 0.0181,
      (3, 1) -> 0.01547, (3, 2) -> 0.0672, (3, 3) -> 0.2113, (4, 1) -> 0.01344, (4, 2) -> 0.49856, (4, 3) -> 0.0052)
    exact.filter(_._2 > 0).keySet must beEqualTo(expected.keySet)
    expected.forall { case (st, p) => math.abs(exact(st) - p) < 1e-12 } must beTrue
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
    // as in the community answer: the policy selected, and 1/5 of the time in each of five squares, from (1,1)
    // in (1,1), (1,2) and (1,3) Right and Up tie, and the library takes Up where the answer takes Right
    val utility0001 = ValueIteration(world, 0.0001)
    val answerPolicy = MDP.bestPolicy(world, utility0001) ++ List((1, 1), (1, 2), (1, 3)).map(_ -> (Right: GridAction))
    List((1, 1), (1, 2), (1, 3)).forall { s =>
      math.abs(MDP.qValue(world, s, Right, utility0001) - MDP.qValue(world, s, Up, utility0001)) < 1e-9
    } must beTrue
    answerPolicy must beEqualTo(Map[(Int, Int), GridAction]((1, 1) -> Right, (2, 1) -> GridAction.Left, (3, 1) -> GridAction.Left,
      (4, 1) -> GridAction.Down, (1, 2) -> Right, (3, 2) -> GridAction.Left, (1, 3) -> Right, (2, 3) -> GridAction.Left,
      (3, 3) -> GridAction.Left))
    def answerStep(d: Map[(Int, Int), Double]): Map[(Int, Int), Double] =
      d.toList.flatMap { case (s, p) => world.transition(s, answerPolicy(s)).map { case (next, q) => (next, p * q) } }
        .groupMapReduce(_._1)(_._2)(_ + _)
    val fromStart = (1 to 5000).foldLeft(Map((1, 1) -> 1.0)) { (d, _) =>
      val next = answerStep(d)
      (d.keySet ++ next.keySet).map(s => s -> (d.getOrElse(s, 0.0) + next.getOrElse(s, 0.0)) / 2).toMap
    }
    world.states.forall { s =>
      math.abs(fromStart.getOrElse(s, 0.0) - (if (List((1, 1), (2, 1), (1, 2), (1, 3), (2, 3)).contains(s)) 0.2 else 0.0)) < 1e-9
    } must beTrue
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
    // as in the community answer: the policy in (1,1), (2,1), (3,1), (4,1), (3,2) inside each range of R (thresholds
    // -1.6497, -1.5643, -0.7311, -0.4526, -0.0850, -0.0448, -0.0274, -0.0221), with gamma ~ 1
    def bookPolicy(r: Double): Map[(Int, Int), GridAction] = {
      val world = FourByThreeWorld(stepReward = r, gamma = 0.999999)
      MDP.bestPolicy(world, ValueIteration(world, 1e-6))
    }
    val table = List(
      -1.8   -> "Right Right Right Up Right",
      -1.6   -> "Right Right Right Up Up",
      -1.1   -> "Right Right Up Up Up",
      -0.6   -> "Up Right Up Up Up",
      -0.27  -> "Up Right Up Left Up",
      -0.065 -> "Up Left Up Left Up",
      -0.036 -> "Up Left Left Left Up",
      -0.025 -> "Up Left Left Left Left",
      -0.012 -> "Up Left Left Down Left"
    )
    table.map { case (r, _) => List((1, 1), (2, 1), (3, 1), (4, 1), (3, 2)).map(bookPolicy(r)).mkString(" ") } must
      beEqualTo(table.map(_._2))
    table.forall {
      case (r, _) =>
        val pi = bookPolicy(r)
        pi((1, 2)) == Up && List((1, 3), (2, 3), (3, 3)).forall(pi(_) == Right)
    } must beTrue
    // the expected utility of Up and Left from (3,1) at R = -0.06, with the terminal rewards as utilities
    val world   = FourByThreeWorld(stepReward = -0.06, gamma = 0.999999)
    val utility = ValueIteration(world, 1e-6)
    List[GridAction](Up, GridAction.Left).map { a =>
      math.round(world.transition((3, 1), a).map { case (t, p) => p * (utility(t) + world.terminals.getOrElse(t, 0.0)) }.sum * 1000)
    } must beEqualTo(List(568L, 509L))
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
    // as in the community answer: policies (top row first) and utilities
    val arrows = Map("Up" -> "^", "Down" -> "v", "Left" -> "<", "Right" -> ">")
    val cells  = for { y <- List(3, 2, 1); x <- List(1, 2, 3) } yield (x, y)
    val table = List(
      -100.0 -> (("> > . v > ^ > > ^", List(-103.16, 8.46, 10, 3.51, 7.11, 8.46, 4.37, 5.79, 6.97))),
      -3.0   -> (("> > . > > ^ > > ^", List(4.72, 8.46, 10, 5.56, 7.11, 8.46, 4.59, 5.79, 6.97))),
      0.0    -> (("> > . ^ ^ ^ ^ ^ ^", List(8.21, 8.48, 10, 6.90, 7.23, 8.48, 5.61, 5.98, 7.00))),
      3.0    -> (("^ < . ^ < v ^ < <", List(251.36, 246.45, 10, 246.45, 242.14, 230.64, 241.67, 237.93, 233.38)))
    )
    table.forall {
      case (r, (policy, utilities)) =>
        val world = new ThreeByThree(r)
        val u     = ValueIteration(world, 1e-8)
        // Up and Left into the corner tie for r = 3
        val pi = MDP.bestPolicy(world, u).map { case (c, a) => c -> (if (r == 3.0 && c == ((1, 3)) && a == "Left") "Up" else a) }
        val values = cells.map(c => if (world.isTerminal(c)) 10.0 else u(c))
        cells.map(c => pi.get(c).map(arrows).getOrElse(".")).mkString(" ") == policy &&
        values.map(v => math.round(v * 100)) == utilities.map(v => math.round(v * 100))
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
    // as in the community answer, with the reward of a square received in it, i.e., on leaving it
    gammaStar must beCloseTo(0.98440, 1e-5)
    List(0.9 -> 36.900, 0.98 -> 7.348, 0.99 -> -12.635).forall {
      case (gamma, up) =>
        val world = new HundredOneByThree(gamma, rewardOnLeaving = true)
        val u     = ValueIteration(world, 1e-9)
        math.abs(MDP.qValue(world, "start", "Up", u) - up) < 1e-3 && math.abs(MDP.qValue(world, "start", "Down", u) + up) < 1e-3
    } must beTrue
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
    // as in the community answer: the steps of policy iteration, with the policies evaluated to convergence
    def steps(gamma: Double, start: Map[Int, String]): List[(String, List[Double])] = {
      val world = new ThreeStates(gamma)
      @tailrec def loop(pi: Map[Int, String], acc: List[(String, List[Double])]): List[(String, List[Double])] = {
        val v    = PolicyIteration.policyEvaluation(pi, Map(1 -> 0.0, 2 -> 0.0, 3 -> 0.0), world, 5000)
        val step = (pi(1) + pi(2), List(v(1), v(2)).map(x => math.round(x * 100) / 100.0))
        val next = MDP.bestPolicy(world, v)
        if (next == pi) (step :: acc).reverse else loop(next, step :: acc)
      }
      loop(start, Nil)
    }
    steps(1.0, Map(1 -> "b", 2 -> "b")) must beEqualTo(List(("bb", List(-10.0, -20.0)), ("ba", List(-10.0, -12.5))))
    steps(0.9, Map(1 -> "a", 2 -> "a")) must
      beEqualTo(List(("aa", List(-14.68, -15.32)), ("bb", List(-5.26, -10.53)), ("ba", List(-5.26, -7.06))))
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
    // as in the community answer: the utilities of the book (gamma = 1)
    val book    = FourByThreeWorld(gamma = 0.999999)
    val utility = ValueIteration(book, 1e-7)
    book.states.filterNot(book.isTerminal).map(s => s -> math.round(utility(s) * 1000)).toMap must beEqualTo(
      Map((1, 1) -> 705L, (1, 2) -> 762L, (1, 3) -> 812L, (2, 1) -> 655L, (2, 3) -> 868L, (3, 1) -> 611L, (3, 2) -> 660L,
        (3, 3) -> 918L, (4, 1) -> 388L)
    )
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
    // as in the community answer: in the prisoner's dilemma (rows and columns: testify, refuse) testify is dominant for
    // both players, and (testify, testify) is the only Nash equilibrium
    val (ali, bo): (Payoff, Payoff) = (Vector(Vector(-5.0, 0.0), Vector(-10.0, -1.0)), Vector(Vector(-5.0, -10.0), Vector(0.0, -1.0)))
    (StrategicGames.dominantStrategy(ali), StrategicGames.dominantStrategy(bo.transpose)) must beEqualTo((Some(0), Some(0)))
    StrategicGames.pureNashEquilibria(ali, bo) must beEqualTo(List((0, 0)))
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
    // as in the community answer: 1/9 for rock, paper and scissors, 1/3 for fire and water
    solution.rowStrategy.zip(List(1.0 / 9, 1.0 / 9, 1.0 / 9, 1.0 / 3, 1.0 / 3)).forall { case (x, y) => math.abs(x - y) < 1e-6 } must
      beTrue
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
    // as in the community answer: value 0, both players play [1/4: one; 1/2: two; 1/4: three]
    payoff must beEqualTo(Vector(Vector(2.0, -3.0, 4.0), Vector(-3.0, 4.0, -5.0), Vector(4.0, -5.0, 6.0)))
    solution.value must beCloseTo(0.0, 1e-7)
    (solution.rowStrategy ++ solution.columnStrategy).zip(List(0.25, 0.5, 0.25, 0.25, 0.5, 0.25)).forall {
      case (a, b) => math.abs(a - b) < 1e-6
    } must beTrue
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
    // as in the community answer: (3, 3) is not Pareto optimal, the outcomes better for both are these
    (for { i <- 0 until 3; j <- 0 until 3 if fed(i)(j) > 3 && politicians(i)(j) > 3 } yield (fed(i)(j), politicians(i)(j))).toSet must
      beEqualTo(Set((9.0, 4.0), (5.0, 5.0), (6.0, 6.0), (4.0, 9.0)))
  }

  // 17-Making-Complex-Decision/ex_4
  "ch17_ex4: the maximum of the rewards is not separable, but additive rewards on (state, maximum) give it" in {
    val r                            = Map('a' -> 5, 'b' -> 1, 'c' -> 3)
    def uMax(sequence: List[Char]): Int = sequence.map(r).max
    val (first, second)              = ('a' :: List.fill(10)('b'), 'a' :: List.fill(10)('c'))
    (uMax(first), uMax(second)) must beEqualTo((5, 5)) // as in the community answer: indifferent
    (uMax(first.tail), uMax(second.tail)) must beEqualTo((1, 3)) // as in the community answer: tails differ
    // on augmented states (s, max so far), additive rewards m' - m telescope to the maximum
    List(first, second, "bcab".toList, "cbb".toList).forall { sequence =>
      val (_, total) = sequence.tail.foldLeft((r(sequence.head), r(sequence.head))) {
        case ((m, sum), s) => (math.max(m, r(s)), sum + math.max(m, r(s)) - m)
      }
      total == uMax(sequence)
    } must beTrue // as in the community answer
  }

  // 17-Making-Complex-Decision/ex_8
  "ch17_ex8: the max-norm distance of two vectors bounds that of their maxima, so the Bellman update contracts" in {
    val world  = FourByThreeWorld(gamma = 0.9)
    val random = new Random(8L)
    def bellman(u: Map[(Int, Int), Double]): Map[(Int, Int), Double] =
      world.states.map { s =>
        s -> (if (world.isTerminal(s)) 0.0 else world.actions(s).map(a => MDP.qValue(world, s, a, u)).max)
      }.toMap
    List.fill(100) {
      val (f, g) = (List.fill(4)(random.nextDouble() * 10 - 5), List.fill(4)(random.nextDouble() * 10 - 5))
      val u      = world.states.map(_ -> (random.nextDouble() * 6 - 3)).toMap
      val v      = world.states.map(_ -> (random.nextDouble() * 6 - 3)).toMap
      val (bu, bv) = (bellman(u), bellman(v))
      val distance = world.states.map(s => math.abs(u(s) - v(s))).max
      math.abs(f.max - g.max) <= f.zip(g).map { case (x, y) => math.abs(x - y) }.max + 1e-12 && // part (a)
      world.states.map(s => math.abs(bu(s) - bv(s))).max <= world.gamma * distance + 1e-12 // as in the community answer
    }.forall(identity) must beTrue
  }

  // 17-Making-Complex-Decision/ex_21
  "ch17_ex21: in the repeated prisoner's dilemma refusing and testifying are worth the same at X = 0.2" in {
    def refuse(x: Double): Double  = -1 / (1 - x)
    def testify(x: Double): Double = -5 * x / (1 - x)
    refuse(0.2) must beCloseTo(-1.25, 1e-12) // as in the community answer
    testify(0.2) must beCloseTo(-1.25, 1e-12) // as in the community answer
    (math.round(refuse(0.05) * 1000), math.round(testify(0.05) * 1000)) must beEqualTo((-1053L, -263L)) // as in the community answer
    // the same values by summing the discounted streams of payoffs
    List(0.05, 0.2, 0.5).forall { x =>
      math.abs((0 until 2000).map(t => -math.pow(x, t.toDouble)).sum - refuse(x)) < 1e-9 &&
      math.abs((1 until 2000).map(t => -5 * math.pow(x, t.toDouble)).sum - testify(x)) < 1e-9
    } must beTrue
    // refuse - testify = (5x - 1) / (1 - x) vanishes at 0.2
    (refuse(0.2) - testify(0.2)) must beCloseTo(0.0, 1e-12) // as in the community answer
    (refuse(0.19) - testify(0.19)) * (refuse(0.21) - testify(0.21)) must beLessThan(0.0)
  }

  // 17-Making-Complex-Decision/ex_25
  "ch17_ex25: the expected scores of the home and visitor teams, and when both prefer the pact" in {
    def expected(p: Double, q: Double): (Double, Double) =
      (2 * p + 0.22 * (2 * q + 1 * (0.9 - q) + 1 * 0.1), 2 * (0.78 - p) + 0.22 * (2 * (0.9 - q) + 1 * q + 1 * 0.1))
    val random = new Random(25L)
    List.fill(200) {
      val (p, q)          = (random.nextDouble() * 0.78, random.nextDouble() * 0.9)
      val (home, visitor) = expected(p, q)
      val pact            = 1 + q > home && 1.9 - q > visitor
      math.abs(home - (2 * p + 0.22 * (1 + q))) < 1e-9 && // as in the community answer
      math.abs(visitor - (1.56 - 2 * p + 0.22 * (1.9 - q))) < 1e-9 && // as in the community answer
      math.abs(home + visitor - 2.198) < 1e-9 && // as in the community answer
      pact == (0.039 + 0.39 * q < p && p < 0.39 + 0.39 * q) // as in the community answer
    }.forall(identity) must beTrue
    (math.round((0.039 + 0.39 * 0.45) * 100), math.round(0.39 * 1.45 * 100)) must beEqualTo((21L, 57L)) // as in the community answer
  }

  import Exercises17Partial._

  // 17-Making-Complex-Decision/ex_6
  "ch17_ex6: the formulations with R(s, a, s'), R(s, a) and R(s) have the same optimal policy" in {
    val random = new Random(176L)
    val (ss, acts, gamma) = (List("a", "b", "c"), List("x", "y"), 0.9)
    List.fill(5) {
      val t = (for { s <- ss; a <- acts } yield {
        val w = ss.map(_ => random.nextDouble() + 0.05)
        (s, a) -> ss.zip(w.map(_ / w.sum))
      }).toMap
      val r3 = (for { s <- ss; a <- acts; s1 <- ss } yield (s, a, s1) -> (random.nextDouble() * 2 - 1)).toMap
      def r2(s: String, a: String): Double = t((s, a)).map { case (s1, p) => p * r3((s, a, s1)) }.sum
      def solve(q: (String, String, Map[String, Double]) => Double): Map[String, String] = {
        val v = (1 to 2000).foldLeft(ss.map(_ -> 0.0).toMap) { (v, _) => ss.map(s => s -> acts.map(q(s, _, v)).max).toMap }
        ss.map(s => s -> acts.maxBy(q(s, _, v))).toMap
      }
      val pi3 = solve((s, a, v) => t((s, a)).map { case (s1, p) => p * (r3((s, a, s1)) + gamma * v(s1)) }.sum)
      val pi2 = solve((s, a, v) => r2(s, a) + gamma * t((s, a)).map { case (s1, p) => p * v(s1) }.sum)
      // R(s): a state s|a after the decision carries R(s, a), and each step is split in two of discount sqrt(gamma)
      val split = new MDP[String, String] {
        val states: List[String]          = statesOf(ss, acts)
        val initialState: String          = "a"
        val gamma: Double                 = math.sqrt(0.9)
        def actions(s: String): List[String] = if (s.contains("|")) List("go") else List("x", "y")
        def transition(s: String, a: String): List[(String, Double)] =
          if (s.contains("|")) t((s.takeWhile(_ != '|'), s.dropWhile(_ != '|').drop(1))) else List((s"$s|$a", 1.0))
        def reward(s: String, a: String, sPrime: String): Double =
          if (s.contains("|")) r2(s.takeWhile(_ != '|'), s.dropWhile(_ != '|').drop(1)) else 0.0
      }
      val pi1 = MDP.bestPolicy(split, ValueIteration(split, 1e-9)).filter { case (s, _) => !s.contains("|") }
      pi2 == pi3 && pi1 == pi3
    }.forall(b => b) must beTrue
  }

  // 17-Making-Complex-Decision/ex_9
  "ch17_ex9: two-player value iteration on the line game reaches the minimax result" in {
    (3 to 6).forall { n =>
      val u     = lineGameValues(n)
      val start = (1, n, true)
      val best  = lineMoves(n, start).maxBy(u)
      u(start) == (if (n % 2 == 0) 1 else -1) && u(best) == u(start)
    } must beTrue
    // as in the community answer: the final U_A / U_B of the nonterminal states for n = 4
    val u = lineGameValues(4)
    val expected = Map((1, 4) -> ((1, -1)), (2, 4) -> ((1, 1)), (3, 4) -> ((1, 1)), (1, 3) -> ((-1, -1)), (2, 3) -> ((1, -1)),
      (1, 2) -> ((-1, -1)), (3, 2) -> ((1, -1)))
    expected.map { case ((a, b), _) => (a, b) -> ((u((a, b, true)), u((a, b, false)))) } must beEqualTo(expected)
  }

  // 17-Making-Complex-Decision/ex_15
  "ch17_ex15: the belief update of the 4x3 POMDP with a sensor that counts the walls" in {
    val world  = FourByThreeWorld()
    val walls  = (s: (Int, Int)) => GridAction.all.count(d => !world.states.contains(stepFrom(s, d)))
    val pomdp = POMDP[(Int, Int), GridAction, Int](
      world.states,
      GridAction.all,
      List(0, 1, 2, 3, 4),
      (s, a) => if (world.isTerminal(s)) List((s, 1.0)) else world.transition(s, a),
      (e, s) => if (walls(s) == e) 1.0 else 0.0,
      s => world.terminals.getOrElse(s, -0.04),
      0.95
    )
    val process = DecisionProcess(pomdp)
    val b0      = world.states.map(s => s -> (if (world.isTerminal(s)) 0.0 else 1.0 / 9)).toMap
    // Bayes' rule by hand: predict with the transition model of Left, weigh by the sensor and normalize
    def bayes(b: Map[(Int, Int), Double]): Map[(Int, Int), Double] = {
      val predicted = world.states.map { s1 =>
        s1 -> world.states.map { s =>
          val outcomes = if (world.isTerminal(s)) List((s, 1.0)) else world.transition(s, GridAction.Left)
          b.getOrElse(s, 0.0) * outcomes.collect { case (t, p) if t == s1 => p }.sum
        }.sum
      }
      val weighted = predicted.map { case (s, p) => s -> (if (walls(s) == 1) p else 0.0) }
      val total    = weighted.map(_._2).sum
      weighted.map { case (s, p) => s -> p / total }.toMap
    }
    // as in the community answer, with its sensor that tells one adjacent wall (observation 0) from two, wrong with
    // probability 0.1, the states sorted
    val noisy = DecisionProcess(POMDP[(Int, Int), GridAction, Int](
      world.states,
      GridAction.all,
      List(0, 1),
      (s, a) => if (world.isTerminal(s)) List((s, 1.0)) else world.transition(s, a),
      (e, s) => if ((walls(s) == 1) == (e == 0)) 0.9 else 0.1,
      s => world.terminals.getOrElse(s, -0.04),
      0.95
    ))
    val sorted = world.states.sorted
    val c1 = DynamicDecisionNetwork.updateBelief(noisy, b0, GridAction.Left, 0)
    val c2 = DynamicDecisionNetwork.updateBelief(noisy, c1, GridAction.Left, 0)
    sorted.map(c1).zip(List(9.0 / 137, 5.0 / 137, 9.0 / 137, 5.0 / 137, 5.0 / 137, 45.0 / 137, 45.0 / 137, 9.0 / 137, 1.0 / 274,
      9.0 / 274, 0.0)).forall { case (x, y) => math.abs(x - y) < 1e-9 } must beTrue
    sorted.map(c2).zip(List(9.0 / 445, 29.0 / 3115, 9.0 / 445, 37.0 / 623, 41.0 / 3115, 423.0 / 3115, 1863.0 / 3115, 243.0 / 3115,
      1.0 / 12460, 117.0 / 1780, 0.0)).forall { case (x, y) => math.abs(x - y) < 1e-9 } must beTrue
    // the probability 137/450 of the first observation
    sorted.map { s1 =>
      sorted.map(s => b0(s) * (if (world.isTerminal(s)) (if (s == s1) 1.0 else 0.0) else world.transition(s, GridAction.Left).collect {
        case (t, p) if t == s1 => p
      }.sum)).sum * (if (walls(s1) == 1) 0.9 else 0.1)
    }.sum must beCloseTo(137.0 / 450, 1e-12)
    val b1 = DynamicDecisionNetwork.updateBelief(process, b0, GridAction.Left, 1)
    val b2 = DynamicDecisionNetwork.updateBelief(process, b1, GridAction.Left, 1)
    List((b1, bayes(b0)), (b2, bayes(bayes(b0)))).forall {
      case (got, want) =>
        math.abs(got.values.sum - 1) < 1e-12 &&
        world.states.forall(s => math.abs(got.getOrElse(s, 0.0) - want(s)) < 1e-12) &&
        world.states.forall(s => walls(s) == 1 || got.getOrElse(s, 0.0) == 0.0)
    } must beTrue
  }

  // 17-Making-Complex-Decision/ex_17
  "ch17_ex17: value iteration on a two-state POMDP gives a convex utility above that of always the same action" in {
    // the actions stay (0) and go (1); the sensor sees state 0 right 90% of the time, state 1 half of the time
    val t = Vector(Vector(Vector(0.9, 0.1), Vector(0.1, 0.9)), Vector(Vector(0.1, 0.9), Vector(0.9, 0.1)))
    val e = Vector(Vector(0.9, 0.1), Vector(0.5, 0.5))
    val pomdp = POMDP[Int, Int, Int](
      List(0, 1),
      List(0, 1),
      List(0, 1),
      (s, a) => List((0, t(a)(s)(0)), (1, t(a)(s)(1))),
      (o, s) => e(s)(o),
      s => s.toDouble,
      0.8
    )
    val plans = POMDPValueIteration(pomdp, 0.1)
    def envelope(x: Double): Double = plans.map(p => (1 - x) * p.alpha(0) + x * p.alpha(1)).max
    (1 until 100).forall(i => envelope(i / 100.0) <= (envelope((i - 1) / 100.0) + envelope((i + 1) / 100.0)) / 2 + 1e-9) must
      beTrue
    List(0, 1).forall { a =>
      val alpha = (1 to 2000).foldLeft(Vector(0.0, 0.0)) { (al, _) =>
        Vector.tabulate(2)(s => s.toDouble + 0.8 * (t(a)(s)(0) * al(0) + t(a)(s)(1) * al(1)))
      }
      (0 to 10).forall { i =>
        val x = i / 10.0
        envelope(x) >= (1 - x) * alpha(0) + x * alpha(1) - 0.1
      }
    } must beTrue
    // as in the community answer: with gamma = 0.9 and epsilon = 1, Stay (0) and Go (1) only; U(1) - U(0) = 1, Go below
    // b = 0.5 and Stay above, and the utilities approach U(0) = 6.5897, U(0.5) = 6.4826 within epsilon
    val answerPomdp = pomdp.copy(gamma = 0.9)
    val answerPlans = POMDPValueIteration(answerPomdp, 1.0)
    def value(p: AlphaPlan[Int, Int], x: Double): Double = (1 - x) * p.alpha(0) + x * p.alpha(1)
    def answerEnvelope(x: Double): Double = answerPlans.map(value(_, x)).max
    def firstAction(x: Double): Option[Int] = answerPlans.maxBy(value(_, x)).plan match {
      case PlanStep(a, _) => Some(a)
      case _              => None
    }
    answerEnvelope(1.0) - answerEnvelope(0.0) must beCloseTo(1.0, 1e-6)
    (0 until 50).forall(i => firstAction(i / 100.0).contains(1)) must beTrue
    (51 to 100).forall(i => firstAction(i / 100.0).contains(0)) must beTrue
    (6.5897 - answerEnvelope(0.0) > 0 && 6.5897 - answerEnvelope(0.0) < 1) must beTrue
    (6.4826 - answerEnvelope(0.5) > 0 && 6.4826 - answerEnvelope(0.5) < 1) must beTrue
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
    // the reward of the state, received on leaving it, and the utility 10 of the terminal state, discounted as the
    // utility of the next state
    def reward(s: (Int, Int), a: String, sPrime: (Int, Int)): Double =
      stateReward(s) + (if (sPrime == ((3, 3))) gamma * stateReward(sPrime) else 0.0)
  }

  /**
   * The 101x3 world of exercise 17.11: from the start, Up leads to a row of rewards +50, -1, ..., -1 and Down to
   * one of -50, +1, ..., +1, each of 101 squares, then to a terminal state; the reward of a square is received when
   * entering it, or when leaving it as with the reward R(s) of the book.
   */
  final class HundredOneByThree(val gamma: Double, rewardOnLeaving: Boolean = false) extends MDP[String, String] {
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
    def reward(s: String, a: String, sPrime: String): Double = squareReward(if (rewardOnLeaving) s else sPrime)
    private def squareReward(square: String): Double = square match {
      case "start"                       => 0.0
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

/** Helpers of the exercises of chapter 17. */
object Exercises17Partial {

  def statesOf(states: List[String], actions: List[String]): List[String] =
    states ++ (for { s <- states; a <- actions } yield s"$s|$a")

  def stepFrom(s: (Int, Int), d: GridAction): (Int, Int) = d match {
    case GridAction.Up    => (s._1, s._2 + 1)
    case GridAction.Down  => (s._1, s._2 - 1)
    case GridAction.Left  => (s._1 - 1, s._2)
    case GridAction.Right => (s._1 + 1, s._2)
  }

  /** The line game: A on a, B on b, and who moves; the moves to a neighboring square, jumping over the other. */
  def lineMoves(n: Int, s: (Int, Int, Boolean)): List[(Int, Int, Boolean)] = {
    val (a, b, aToMove) = s
    if (a == n || b == 1) Nil
    else {
      val (me, other) = if (aToMove) (a, b) else (b, a)
      List(-1, 1).flatMap { d =>
        val to = if (me + d == other) me + 2 * d else me + d
        if (to >= 1 && to <= n) List(if (aToMove) (to, b, false) else (a, to, true)) else Nil
      }
    }
  }

  /** Value iteration for two players: A maximizes and B minimizes, from the rewards of the end states. */
  def lineGameValues(n: Int): Map[(Int, Int, Boolean), Int] = {
    val states = for { a <- (1 to n).toList; b <- (1 to n).toList if a != b; turn <- List(true, false) } yield (a, b, turn)
    def reward(s: (Int, Int, Boolean)): Int = if (s._1 == n) 1 else if (s._2 == 1) -1 else 0
    @scala.annotation.tailrec
    def loop(u: Map[(Int, Int, Boolean), Int], iteration: Int): Map[(Int, Int, Boolean), Int] = {
      val next = states.map { s =>
        val values = lineMoves(n, s).map(u)
        s -> (if (values.isEmpty) reward(s) else if (s._3) values.max else values.min)
      }.toMap
      if (next == u || iteration >= 1000) next else loop(next, iteration + 1)
    }
    loop(states.map(s => s -> reward(s)).toMap, 0)
  }
}
