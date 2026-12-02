package aima.core.exercises

import aima.core.agent.StatelessAgent
import aima.core.learning.reinforcement.FourByThreeWorld.{Cell, Move}
import aima.core.learning.reinforcement._
import aima.core.mdp.{GridAction, MDP, ValueIteration}
import aima.core.search.problems.{TicTacToe, TicTacToeState}
import org.specs2.mutable.Specification

import scala.collection.mutable
import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises of chapter 21 (Reinforcement Learning) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises21Spec extends Specification {

  // 21-Reinforcement-Learning/ex_1
  "ch21_ex1: passive ADP, TD and direct utility estimation approach the utilities of policy evaluation" in {
    val world = FourByThreeWorld.environment
    val pi    = FourByThreeWorld.optimalPolicy
    // policy evaluation on the true model, with discount 1
    val evaluated = (1 to 1000).foldLeft(FourByThreeWorld.cells.map(_ -> 0.0).toMap) { (u, _) =>
      FourByThreeWorld.cells.map { c =>
        val future = pi.get(c).fold(0.0)(m => FourByThreeWorld.transition(c, m).map { case (n, p) => p * u(n) }.sum)
        c -> (FourByThreeWorld.reward(c) + future)
      }.toMap
    }
    // the states that the policy visits often from (1, 1)
    val path = List(Cell(1, 1), Cell(1, 2), Cell(1, 3), Cell(2, 3), Cell(3, 3))
    def farthest(u: Map[Cell, Double]): Double = path.map(c => math.abs(u.getOrElse(c, 0.0) - evaluated(c))).max

    val adp = world.runTrials(new PassiveADPAgent[Cell, Move](pi, world.isTerminal, 1.0), PassiveADPAgentState[Cell, Move], 500, new Random(211L))
    val td  = world.runTrials(new PassiveTDAgent[Cell, Move](pi, world.isTerminal, 1.0), PassiveTDAgentState[Cell, Move], 2000, new Random(212L))
    val due = world.runTrials(new PassiveDUEAgent[Cell, Move](pi, world.isTerminal, 1.0), PassiveDUEAgentState[Cell], 500, new Random(213L))
    evaluated(Cell(1, 1)) must beCloseTo(0.705, 0.002)
    farthest(adp.u) must beLessThan(0.1)
    farthest(td.u) must beLessThan(0.1)
    farthest(due.u) must beLessThan(0.1)
  }

  import Exercises21Partial._

  // 21-Reinforcement-Learning/ex_3
  "ch21_ex3: prioritized sweeping with few updates per step learns the utilities of full ADP" in {
    val world = FourByThreeWorld.environment
    val pi    = FourByThreeWorld.optimalPolicy
    val full  = world.runTrials(new PassiveADPAgent[Cell, Move](pi, world.isTerminal, 1.0), PassiveADPAgentState[Cell, Move], 40, new Random(213L))
    val swept = new PrioritizedSweeping(pi, world.isTerminal, 1.0, 5)
    val random = new Random(213L)
    (1 to 40).foreach { _ =>
      @scala.annotation.tailrec
      def trial(s: Cell): Unit = {
        swept.perceive(s, world.reward(s))
        if (!world.isTerminal(s)) trial(world.sample(s, pi(s), random))
      }
      trial(world.initialState)
      swept.endTrial()
    }
    swept.updates must beLessThanOrEqualTo(5 * (swept.steps + 40))
    List(Cell(1, 1), Cell(1, 2), Cell(1, 3), Cell(2, 3), Cell(3, 3)).forall { c =>
      math.abs(swept.u.getOrElse(c, 0.0) - full.u.getOrElse(c, 0.0)) < 0.05
    } must beTrue
  }

  // 21-Reinforcement-Learning/ex_6
  "ch21_ex6: Q-learning on the observable vacuum world learns to clean both squares at once" in {
    type V = (String, Boolean, Boolean)
    val states: List[V] = for { l <- List("A", "B"); a <- List(false, true); b <- List(false, true) } yield (l, a, b)
    def terminal(s: V): Boolean = !s._2 && !s._3
    val env = RLEnvironment[V, String](
      states,
      ("A", true, true),
      s => if (terminal(s)) Nil else List("Left", "Right", "Suck"),
      (s, a) => List((a match {
        case "Left"  => ("A", s._2, s._3)
        case "Right" => ("B", s._2, s._3)
        case _       => if (s._1 == "A") ("A", false, s._3) else ("B", s._2, false)
      }, 1.0)),
      s => if (terminal(s)) 1.0 else -0.1,
      terminal
    )
    val random = new Random(216L)
    val agent  = new QLearningAgent[V, String](env.actions, terminal, 0.9, 3, 2.0, random)
    val starts = states.filterNot(terminal)
    val learned = (0 until 400).foldLeft(QLearningAgentState[V, String]) { (st, i) =>
      env.copy(initialState = starts(i % starts.size)).runTrial(agent, st, random)
    }
    starts.forall { start =>
      @scala.annotation.tailrec
      def walk(s: V, steps: Int): Int =
        if (terminal(s) || steps > 3) steps
        else agent.greedyAction(learned, s) match {
          case Some(a) => walk(env.transition(s, a).head._1, steps + 1)
          case None    => 100
        }
      walk(start, 0) <= 3
    } must beTrue
    // as in the community answer, on its rewards (1 at the end, -0.1 per dirty square and -0.05 per step): the optimal
    // plans, and the true utilities 0.2225, 0.75 and 0.525 that max_a Q(s, a) learns
    def reward(s: V): Double = if (terminal(s)) 1.0 else -0.1 * ((if (s._2) 1 else 0) + (if (s._3) 1 else 0)) - 0.05
    val next = (s: V, a: String) => env.transition(s, a).head._1
    val utility = (1 to 100).foldLeft(states.map(s => s -> 0.0).toMap) { (u, _) =>
      states.map(s => s -> (if (terminal(s)) 1.0 else reward(s) + 0.9 * List("Left", "Right", "Suck").map(a => u(next(s, a))).max)).toMap
    }
    def plan(s: V): List[String] =
      if (terminal(s)) Nil
      else {
        val a = List("Left", "Right", "Suck").maxBy(a => utility(next(s, a)))
        a :: plan(next(s, a))
      }
    plan(("A", true, true)) must beEqualTo(List("Suck", "Right", "Suck"))
    (plan(("A", false, true)), plan(("B", true, false))) must beEqualTo((List("Right", "Suck"), List("Left", "Suck")))
    (plan(("A", true, false)), plan(("B", false, true))) must beEqualTo((List("Suck"), List("Suck")))
    List((("A", true, true), 0.2225), (("A", true, false), 0.75), (("A", false, true), 0.525)).forall {
      case (start, u) => List(start, ("B", start._3, start._2)).forall(st => math.abs(utility(st) - u) < 1e-9)
    } must beTrue
  }

  // 21-Reinforcement-Learning/ex_7
  "ch21_ex7: a linear function of x and y fits the utilities learned by direct estimation only with the goal in a corner" in {
    val residuals = List((9, 9), (4, 4)).map { goal =>
      val world  = new Grid10(goal, deterministic = false)
      val policy = MDP.bestPolicy(world, ValueIteration(world, 1e-4))
      val env    = world.environment
      val agent  = new PassiveDUEAgent[(Int, Int), GridAction](policy, world.isTerminal, world.gamma)
      val random = new Random(217L)
      val starts = world.states.filterNot(world.isTerminal)
      val learned = (1 to 150).foldLeft(PassiveDUEAgentState[(Int, Int)]) { (st, _) =>
        env.copy(initialState = starts(random.nextInt(starts.size))).runTrial(agent, st, random)
      }
      val seen = learned.u.keys.toList
      leastSquaresResidual(seen.map { case (x, y) => Vector(1.0, x.toDouble, y.toDouble) }, seen.map(learned.u)) / seen.size
    }
    residuals.head must beLessThan(residuals(1) / 4)
    // the values of scala.util.Random with this seed; the book fixes no outcome
    residuals.zip(List(0.005994535408726161, 0.03802351363131706)).forall {
      case (r, x) => math.abs(r - x) < 1e-12
    } must beTrue
    // as in the community answer: the mean absolute errors (tabular, linear) w.r.t. the true utilities, with the
    // features (1, x, y) scaled to [0, 1]
    val random = new Random(7L)
    val errors = List((9, 9), (4, 4)).map { goal =>
      val world = new Grid10(goal, deterministic = false, gamma = 0.999)
      dueErrors(world.environment, MDP.bestPolicy(world, ValueIteration(world, 1e-4)),
        (s: (Int, Int)) => Vector(1.0, s._1 / 9.0, s._2 / 9.0), random)
    } :+ dueErrors(FourByThreeWorld.environment, FourByThreeWorld.optimalPolicy,
      (c: Cell) => Vector(1.0, (c.x - 1) / 3.0, (c.y - 1) / 2.0), random)
    // U is about linear in x and y with the goal in the corner, not in the middle: there the linear estimates are
    // close to the tabular ones and to the true utilities, elsewhere worse than the tabular ones; unlike the community
    // answer, the linear ones are not better than the tabular ones in the corner, since this DUE keeps the running
    // average of the rewards-to-go, while that of aima-python halves the old estimate at each trial
    val List(corner, middle, fourByThree) = errors
    corner(1) must beLessThan(middle(1) / 2)
    middle(1) must beGreaterThan(middle(0))
    fourByThree(1) must beGreaterThan(fourByThree(0))
    corner(2) must beLessThan(middle(2) / 2)
    // the values of scala.util.Random with this seed; they cannot equal those of aima-python, (0.044, 0.020),
    // (0.030, 0.145) and (0.076, 0.117)
    errors.flatMap(_.take(2)).zip(List(0.024053116058670276, 0.03653408465607462, 0.02036099014884752,
      0.15361353657984764, 0.029291178406362497, 0.11268353785308391)).forall {
      case (e, x) => math.abs(e - x) < 1e-12
    } must beTrue
  }

  // 21-Reinforcement-Learning/ex_9
  "ch21_ex9: a tic-tac-toe evaluation learned by TD self-play values the centre and never loses as X to random play" in {
    val game    = TicTacToe()
    val weights = TDSelfPlay(game, TDSelfPlay.ticTacToeFeatures, 1500, 0.02, 0.1, new Random(9L))
    (weights(2) > 0 && weights(3) < 0) must beTrue // the centre is worth having
    (weights(7) < 0 && weights(4) > 0) must beTrue // a pair of the player to move wins
    val random = new Random(9L)
    type Player = TicTacToeState => (Int, Int)
    val learned: Player   = TDSelfPlay.player(game, weights, TDSelfPlay.ticTacToeFeatures, 2)
    val untrained: Player = TDSelfPlay.player(game, Vector.fill(8)(0.0), TDSelfPlay.ticTacToeFeatures, 2)
    val randomPlayer: Player = s => s.moves(random.nextInt(s.moves.size))
    def play(x: Player, o: Player): Int =
      Iterator.iterate(game.initialState)(s => game.result(s, (if (s.toMove == 'X') x else o)(s)))
        .dropWhile(s => !game.isTerminalState(s)).next().utility
    // the games won, drawn and lost against the random player as X and as O, out of 100 each
    def outcomes(p: Player): List[(Int, Int, Int)] = {
      val asX = (1 to 100).map(_ => play(p, randomPlayer))
      val asO = (1 to 100).map(_ => -play(randomPlayer, p))
      List(asX, asO).map(us => (us.count(_ > 0), us.count(_ == 0), us.count(_ < 0)))
    }
    val learnedResults               = outcomes(learned)
    val untrainedResults             = outcomes(untrained)
    val List(learnedX, learnedO)     = learnedResults.map(_._3)
    val List(untrainedX, untrainedO) = untrainedResults.map(_._3)
    learnedX must_== 0
    learnedX + learnedO must beLessThan(untrainedX + untrainedO)
    // the values of scala.util.Random with this seed; the book fixes no outcome
    val expected = List(0.004681312166578181, 0.09601049212183355, 0.35504427601263244, -0.08544475822280284,
      0.49622601142548434, -0.070742844100394, 0.07464098240718153, -1.2573566279625445)
    weights.toList.zip(expected).forall { case (w, x) => math.abs(w - x) < 1e-12 } must beTrue
    learnedResults must beEqualTo(List((99, 1, 0), (78, 22, 0)))
    untrainedResults must beEqualTo(List((96, 3, 1), (76, 10, 14)))
  }

  // 21-Reinforcement-Learning/ex_10
  "ch21_ex10: the true utilities of deterministic 10x10 worlds, and their linear approximations" in {
    val fits = List((9, 9), (4, 4)).map { goal =>
      val world = new Grid10(goal, deterministic = true)
      val u     = ValueIteration(world, 1e-10)
      def distance(s: (Int, Int)): Int = math.abs(s._1 - goal._1) + math.abs(s._2 - goal._2)
      // d steps of -0.04, the last of which also enters the goal
      def geometric(d: Int): Double = (0 until d).map(t => math.pow(0.9, t.toDouble) * -0.04).sum + math.pow(0.9, d - 1.0)
      val exact = world.states.filterNot(world.isTerminal).forall(s => math.abs(u(s) - geometric(distance(s))) < 1e-6)
      // the fits are on the nonterminal states, whose utility is that of the path to the goal
      val states = world.states.filterNot(world.isTerminal)
      val ys     = states.map(u)
      val xy     = leastSquaresResidual(states.map { case (x, y) => Vector(1.0, x.toDouble, y.toDouble) }, ys)
      val withDistance = leastSquaresResidual(
        states.map { case (x, y) => Vector(1.0, x.toDouble, y.toDouble, distance((x, y)).toDouble, math.pow(0.9, distance((x, y)).toDouble)) },
        ys
      )
      (exact, xy, withDistance)
    }
    fits.forall(_._1) must beTrue
    fits.head._2 must beLessThan(fits(1)._2)
    fits.forall { case (_, xy, withDistance) => withDistance < xy / 10 } must beTrue
    // as in the community answer: the least-squares plane in the book's coordinates (1 to 10) and its sum of squared
    // residuals, for (a) the +1 at (10,10), (b) with the -1 at (10,1), (c) with obstacles, (d) with the wall from (5,2) to
    // (5,9), and (e) the +1 at (5,5); with gamma = 1 and deterministic moves the utility is 1 - 0.04 d, d the length of a
    // shortest path to the +1 that avoids the obstacles and the -1
    def plane(goal: (Int, Int), bad: Option[(Int, Int)], blocked: Set[(Int, Int)]): (List[Double], Double) = {
      val cells = for { x <- (0 until 10).toList; y <- (0 until 10).toList if !blocked.contains((x, y)) } yield (x, y)
      @scala.annotation.tailrec
      def bfs(frontier: List[(Int, Int)], d: Map[(Int, Int), Int]): Map[(Int, Int), Int] = frontier match {
        case Nil => d
        case c :: rest =>
          val next = List((1, 0), (-1, 0), (0, 1), (0, -1)).map { case (dx, dy) => (c._1 + dx, c._2 + dy) }
            .filter(n => cells.contains(n) && !d.contains(n) && !bad.contains(n))
          bfs(rest ++ next, d ++ next.map(_ -> (d(c) + 1)))
      }
      val distance = bfs(List(goal), Map(goal -> 0))
      val u        = cells.map(c => if (c == goal) 1.0 else if (bad.contains(c)) -1.0 else 1 - 0.04 * distance(c))
      val xs       = cells.map { case (x, y) => Vector(1.0, x + 1.0, y + 1.0) }
      // the normal equations, solved by Cramer's rule
      val a = Vector.tabulate(3, 3)((i, j) => xs.map(r => r(i) * r(j)).sum)
      val b = Vector.tabulate(3)(i => xs.zip(u).map { case (r, v) => r(i) * v }.sum)
      def det(m: Vector[Vector[Double]]): Double =
        m(0)(0) * (m(1)(1) * m(2)(2) - m(1)(2) * m(2)(1)) - m(0)(1) * (m(1)(0) * m(2)(2) - m(1)(2) * m(2)(0)) +
          m(0)(2) * (m(1)(0) * m(2)(1) - m(1)(1) * m(2)(0))
      val theta = (0 until 3).toList.map(k => det(a.zipWithIndex.map { case (row, i) => row.updated(k, b(i)) }) / det(a))
      (theta, xs.zip(u).map { case (r, v) => math.pow(r.zip(theta).map { case (p, q) => p * q }.sum - v, 2) }.sum)
    }
    val obstacles = Set((0, 1), (0, 4), (2, 6), (3, 5), (5, 4), (5, 9), (6, 1), (6, 2), (7, 3), (8, 3))
    List(
      (plane((9, 9), None, Set.empty), List(0.2, 0.04, 0.04), 0.0),
      (plane((9, 9), Some((9, 0)), Set.empty), List(0.1836, 0.0311, 0.0489), 2.5307),
      (plane((9, 9), Some((9, 0)), obstacles), List(0.1798, 0.0319, 0.0475), 2.5857),
      (plane((9, 9), Some((9, 0)), (1 until 9).map(y => (4, y)).toSet), List(0.1796, 0.0311, 0.0494), 2.5259),
      (plane((4, 4), None, Set.empty), List(0.8667, -0.0061, -0.0061), 0.6594)
    ).forall {
      case ((theta, sse), coefficients, residual) =>
        theta.zip(coefficients).forall { case (t, c) => math.abs(t - c) < 1e-4 } && math.abs(sse - residual) < 1e-4
    } must beTrue
  }

  // 21-Reinforcement-Learning/ex_11
  "ch21_ex11: REINFORCE and PEGASUS improve on the uniform random policy of the 4x3 world" in {
    val world     = aima.core.mdp.FourByThreeWorld(gamma = 0.9)
    val random    = new Random(2111L)
    val scenarios = List.fill(20)(Vector.fill(200)(random.nextDouble()))
    def value(theta: Map[((Int, Int), GridAction), Double]): Double =
      scenarios.map(rs => rollout(world, theta, rs)._1).sum / scenarios.size
    val initial = value(Map.empty)
    // REINFORCE: theta += alpha G_t grad log pi(a_t | s_t), on fresh episodes
    val reinforce = (1 to 200).foldLeft(Map.empty[((Int, Int), GridAction), Double]) { (theta, _) =>
      val (_, steps, rewards) = rollout(world, theta, Vector.fill(200)(random.nextDouble()))
      steps.indices.foldLeft(theta) { (th, t) =>
        val (s, k, probs) = steps(t)
        val g             = rewards.drop(t).foldRight(0.0)((r, acc) => r + world.gamma * acc)
        GridAction.all.indices.foldLeft(th) { (acc, j) =>
          val key = (s, GridAction.all(j))
          acc.updated(key, acc.getOrElse(key, 0.0) + 0.1 * g * ((if (j == k) 1.0 else 0.0) - probs(j)))
        }
      }
    }
    // PEGASUS: hill climbing on the value of the fixed scenarios
    val (pegasus, best) = (1 to 80).foldLeft((Map.empty[((Int, Int), GridAction), Double], initial)) {
      case ((theta, bestSoFar), _) =>
        val s   = world.states(random.nextInt(world.states.size))
        val a   = GridAction.all(random.nextInt(4))
        val old = theta.getOrElse((s, a), 0.0)
        val candidate = theta.updated((s, a), old + (if (random.nextDouble() < 0.5) 1.0 else -1.0))
        val v         = value(candidate)
        if (v > bestSoFar) (candidate, v) else (theta, bestSoFar)
    }
    value(reinforce) must beGreaterThan(initial + 0.1)
    best must beGreaterThan(initial + 0.1)
    value(pegasus) must beCloseTo(best, 1e-12)
  }
}

/** The worlds, the agents and the fits of the exercises of chapter 21. */
object Exercises21Partial {

  /** Passive ADP with prioritized sweeping: the model is learned from the counts as in ADP, but each percept
    * triggers at most k Bellman updates, on the states whose utilities may have changed the most.
    */
  final class PrioritizedSweeping[S, A](pi: Map[S, A], isTerminal: S => Boolean, gamma: Double, k: Int) {
    val u: mutable.Map[S, Double]                 = mutable.Map.empty
    private val r                                 = mutable.Map.empty[S, Double]
    private val nsa                               = mutable.Map.empty[S, Int]
    private val nsas                              = mutable.Map.empty[(S, S), Int]
    private var previous: Option[S]               = None
    var updates: Int                              = 0
    var steps: Int                                = 0

    private def p(s: S, t: S): Double = nsas.getOrElse((s, t), 0).toDouble / nsa.getOrElse(s, 1)

    private def bellman(s: S): Double =
      if (isTerminal(s)) r(s)
      else r(s) + gamma * nsas.collect { case ((from, to), _) if from == s => p(s, to) * u.getOrElse(to, 0.0) }.sum

    def perceive(s: S, reward: Double): Unit = {
      if (!r.contains(s)) {
        r(s) = reward
        u(s) = reward
      }
      previous.foreach { prev =>
        steps += 1
        nsa(prev) = nsa.getOrElse(prev, 0) + 1
        nsas((prev, s)) = nsas.getOrElse((prev, s), 0) + 1
      }
      val priority = mutable.Map[S, Double](previous.getOrElse(s) -> Double.PositiveInfinity)
      var budget   = k
      while (budget > 0 && priority.nonEmpty) {
        val (x, _) = priority.maxBy(_._2)
        priority -= x
        val updated = bellman(x)
        val delta   = math.abs(updated - u.getOrElse(x, 0.0))
        u(x) = updated
        updates += 1
        budget -= 1
        nsas.keys.collect { case (from, to) if to == x && from != x => from }.foreach { pred =>
          val q = delta * p(pred, x)
          if (q > 1e-12 && q > priority.getOrElse(pred, 0.0)) priority(pred) = q
        }
      }
      previous = if (isTerminal(s)) None else Some(s)
      ()
    }

    def endTrial(): Unit = previous = None

    // the policy is fixed: the actions only matter through it
    def action(s: S): Option[A] = pi.get(s)
  }

  /** A 10x10 world of reward -0.04 per step with one terminal square of +1, with the moves of the 4x3 world or
    * deterministic ones; the reward of the goal comes on entering it.
    */
  final class Grid10(goal: (Int, Int), deterministic: Boolean, val gamma: Double = 0.9)
      extends MDP[(Int, Int), GridAction] {
    val states: List[(Int, Int)] = for { x <- (0 until 10).toList; y <- (0 until 10).toList } yield (x, y)
    val initialState: (Int, Int) = (0, 0)
    def actions(s: (Int, Int)): List[GridAction] = if (s == goal) Nil else GridAction.all
    private def go(s: (Int, Int), d: GridAction): (Int, Int) = {
      val next = d match {
        case GridAction.Up    => (s._1, s._2 + 1)
        case GridAction.Down  => (s._1, s._2 - 1)
        case GridAction.Left  => (s._1 - 1, s._2)
        case GridAction.Right => (s._1 + 1, s._2)
      }
      if (next._1 >= 0 && next._1 < 10 && next._2 >= 0 && next._2 < 10) next else s
    }
    def transition(s: (Int, Int), a: GridAction): List[((Int, Int), Double)] =
      if (deterministic) List((go(s, a), 1.0))
      else {
        val sides = if (a == GridAction.Up || a == GridAction.Down) List(GridAction.Left, GridAction.Right)
        else List(GridAction.Up, GridAction.Down)
        ((a, 0.8) :: sides.map(d => (d, 0.1))).map { case (d, q) => (go(s, d), q) }.groupMapReduce(_._1)(_._2)(_ + _).toList
      }
    def reward(s: (Int, Int), a: GridAction, sPrime: (Int, Int)): Double = -0.04 + (if (sPrime == goal) 1.0 else 0.0)

    /** The world for the passive agents, with the rewards in the states. */
    def environment: RLEnvironment[(Int, Int), GridAction] =
      RLEnvironment(states, initialState, actions, transition, s => if (s == goal) 1.0 else -0.04, isTerminal)
  }

  /** Direct utility estimation with U(s) = theta . features(s): at the end of each trial theta moves by Widrow-Hoff
    * on the reward-to-go of each state of the trial, with gamma = 1; the agent state is theta and the trial so far.
    */
  final class LinearDUEAgent[S, A](
      pi: Map[S, A],
      isTerminal: S => Boolean,
      features: S => Vector[Double],
      alpha: Double
  ) extends StatelessAgent[StateReward[S], Option[A], (Vector[Double], List[(S, Double)])] {
    override val agentFunction: AgentFunction = {
      case (StateReward(sPrime, rPrime), (theta, prior)) =>
        val history = (sPrime, rPrime) :: prior
        if (isTerminal(sPrime)) {
          val samples = history.map(_._1).zip(history.scanLeft(0.0)(_ + _._2).tail).reverse
          (None, (samples.foldLeft(theta) {
            case (t, (s, u)) =>
              val f     = features(s)
              val error = u - t.zip(f).map { case (a, b) => a * b }.sum
              t.zip(f).map { case (a, b) => a + alpha * error * b }
          }, Nil))
        } else (pi.get(sPrime), (theta, history))
    }
  }

  /** The mean absolute errors of the tabular and of the linear DUE estimates w.r.t. the utilities of the policy, and
    * their mean gap, over the visited nonterminal states, after 300 trials of each agent from random starts.
    */
  def dueErrors[S, A](env: RLEnvironment[S, A], pi: Map[S, A], features: S => Vector[Double], random: Random)
      : List[Double] = {
    // policy evaluation on the true model, with discount 1
    val truth = (1 to 2000).foldLeft(env.states.map(_ -> 0.0).toMap) { (u, _) =>
      env.states.map { s =>
        val future = pi.get(s).filterNot(_ => env.isTerminal(s)).fold(0.0) { a =>
          env.transition(s, a).map { case (t, p) => p * u(t) }.sum
        }
        s -> (env.reward(s) + future)
      }.toMap
    }
    val tabular = new PassiveDUEAgent[S, A](pi, env.isTerminal, 1.0)
    val linear  = new LinearDUEAgent[S, A](pi, env.isTerminal, features, 0.05)
    val starts  = env.states.filterNot(env.isTerminal)
    val (tab, (theta, _)) = (1 to 300).foldLeft(
      (PassiveDUEAgentState[S], (Vector.fill(features(starts.head).size)(0.0), List.empty[(S, Double)]))
    ) {
      case ((t, l), _) =>
        val from = env.copy(initialState = starts(random.nextInt(starts.size)))
        val next = from.runTrial(tabular, t, random)
        (next, from.runTrial(linear, l, random))
    }
    def approx(s: S): Double = theta.zip(features(s)).map { case (a, b) => a * b }.sum
    val seen = starts.filter(tab.u.contains)
    def mean(f: S => Double): Double = seen.map(f).sum / seen.size
    List(
      mean(s => math.abs(tab.u(s) - truth(s))),
      mean(s => math.abs(approx(s) - truth(s))),
      mean(s => math.abs(approx(s) - tab.u(s)))
    )
  }

  /** The residual sum of squares of the least-squares fit of ys on the rows of features, by Gauss-Jordan elimination
    * on the normal equations with a tiny ridge, so that features that depend on each other (the distance to a goal
    * in the corner is linear in x and y) leave them solvable.
    */
  def leastSquaresResidual(rows: List[Vector[Double]], ys: List[Double]): Double = {
    val n = rows.head.size
    val a = Array.tabulate(n, n)((i, j) => rows.map(r => r(i) * r(j)).sum + (if (i == j) 1e-9 else 0.0))
    val b = Array.tabulate(n)(i => rows.zip(ys).map { case (r, y) => r(i) * y }.sum)
    for (c <- 0 until n) {
      val pivot = (c until n).maxBy(r => math.abs(a(r)(c)))
      val (rowTmp, bTmp) = (a(c), b(c))
      a(c) = a(pivot)
      a(pivot) = rowTmp
      b(c) = b(pivot)
      b(pivot) = bTmp
      for (r <- 0 until n if r != c) {
        val factor = a(r)(c) / a(c)(c)
        for (k <- c until n) a(r)(k) -= factor * a(c)(k)
        b(r) -= factor * b(c)
      }
    }
    val theta = Vector.tabulate(n)(i => b(i) / a(i)(i))
    rows.zip(ys).map { case (r, y) => math.pow(r.zip(theta).map { case (x, t) => x * t }.sum - y, 2) }.sum
  }

  /** The discounted return of the softmax policy theta from (1, 1), drawing the actions and the outcomes from the
    * fixed numbers rs (so that the estimate is deterministic, as in PEGASUS); also the steps, as (state, action
    * index, action probabilities), and the rewards.
    */
  def rollout(
      world: aima.core.mdp.FourByThreeWorld,
      theta: Map[((Int, Int), GridAction), Double],
      rs: Vector[Double]
  ): (Double, Vector[((Int, Int), Int, Vector[Double])], Vector[Double]) = {
    @scala.annotation.tailrec
    def loop(s: (Int, Int), i: Int, t: Int, g: Double, discount: Double,
             steps: Vector[((Int, Int), Int, Vector[Double])], rewards: Vector[Double])
        : (Double, Vector[((Int, Int), Int, Vector[Double])], Vector[Double]) =
      if (world.isTerminal(s) || t >= 60) (g, steps, rewards)
      else {
        val preferences = GridAction.all.map(a => theta.getOrElse((s, a), 0.0))
        val top         = preferences.max
        val weights     = preferences.map(p => math.exp(p - top))
        val probs       = weights.map(_ / weights.sum).toVector
        val pick        = rs(i % rs.size)
        val k           = probs.scanLeft(0.0)(_ + _).drop(1).indexWhere(_ > pick) match {
          case -1 => probs.size - 1
          case j  => j
        }
        val outcomes = world.transition(s, GridAction.all(k))
        val x        = rs((i + 1) % rs.size)
        val next     = outcomes.zip(outcomes.map(_._2).scanLeft(0.0)(_ + _).drop(1)).find(_._2 > x).map(_._1._1).getOrElse(outcomes.last._1)
        val reward   = world.reward(s, GridAction.all(k), next)
        loop(next, i + 2, t + 1, g + discount * reward, discount * world.gamma, steps :+ ((s, k, probs)), rewards :+ reward)
      }
    loop(world.initialState, 0, 0, 0.0, 1.0, Vector.empty, Vector.empty)
  }
}
