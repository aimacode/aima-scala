package aima.core.exercises

import aima.core.mdp.{DecisionProcess, DynamicDecisionNetwork, MDP, ValueIteration}
import org.specs2.mutable.Specification

import scala.collection.mutable
import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises new in the 4th edition, chapter 17 (Making Complex Decisions), of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises4e17Spec extends Specification {
  import Exercises4e17Spec._

  // 4e/17/UCTT
  "ch4e17_ex1: UCT clears more lines of Tetris than the random policy" in {
    // dropping and clearing lines
    val (board1, _, _)     = drop(Set.empty, 2, 0)
    val (board2, lines, over) = drop(board1, 2, 2)
    (lines == 1 && board2.isEmpty && !over) must beTrue
    // on the same sequences of pieces
    val (chooser, planner) = (new Random(0L), new Random(1L))
    val randomPolicy = (0 until 4).map(s => play((_, piece) => pick(placements(piece), chooser), new Random(s.toLong), 20))
    val withUct      = (0 until 4).map(s => play((board, piece) => uct(board, piece, planner), new Random(s.toLong), 20))
    withUct.sum must beGreaterThan(randomPolicy.sum)
  }

  // 4e/17/CUGD
  "ch4e17_ex4: value iteration on the cube reaches the far corner after 3N steps" in {
    val (n, p, gamma) = (1, 0.5, 0.9)
    val values        = ValueIteration.sequence(cube(n, p, gamma), 400)
    val origin        = (0, 0, 0)
    val k             = values.indexWhere(_(origin) > 0)
    // as in the authors' answer: k = 3N, then (gamma p)^3N / gamma, and V*
    k must_== 3 * n
    close(values(k)(origin), math.pow(gamma * p, 3.0 * n) / gamma) must beTrue
    close(values.last(origin), math.pow(gamma * p / (1 - gamma + gamma * p), 3.0 * n) / gamma) must beTrue
  }

  // 4e/17/VALG
  "ch4e17_ex5: with nonnegative rewards, value iteration rises monotonically to V*" in {
    val random  = new Random(5L)
    val states  = (0 until 4).toList
    val actions = List("a", "b")
    List.fill(20) {
      val transitions = states.map { s =>
        (s, actions.map { a =>
          val w = states.map(_ => random.nextDouble())
          (a, w.zip(states).map { case (x, s1) => (x / w.sum, s1, random.between(0.0, 5.0)) })
        }.toMap)
      }.toMap
      val values = ValueIteration.sequence(mdpWithRewards(transitions, 0.8), 150)
      // V_1 is the best expected reward of one step
      states.forall { s =>
        close(values(1)(s), actions.map(a => transitions(s)(a).map { case (q, _, r) => q * r }.sum).max)
      } &&
      // V_k never decreases and never passes V*
      values.zip(values.tail).forall {
        case (vk, vk1) => states.forall(s => vk(s) <= vk1(s) + 1e-12 && vk(s) <= values.last(s) + 1e-9)
      }
    }.forall(identity) must beTrue
  }

  // 4e/17/GMDP
  "ch4e17_ex6: the discount factor and the changes of the rewards that keep or change the optimal policy" in {
    // (a)(ii) a discount factor can change the optimal policy: two states with a reward of 1 for each move between
    // them, and an exit from B worth 100
    List((0.5, Set("exit")), (0.999, Set("move"))).forall {
      case (gamma, best) =>
        val transitions = Map("A" -> Map("move" -> List((1.0, "B", 1.0))),
          "B" -> Map("move" -> List((1.0, "A", 1.0)), "exit" -> List((1.0, "T", 100.0))))
        val values = ValueIteration.sequence(mdpWithRewards(transitions, gamma, List("T")), 20000)
        optimalActions(transitions, values.last, gamma)("B") == best
    } must beTrue
    // (b) the first grid, with A = (1, 0) and B = (0, 2)
    val exits             = Map((3, 2) -> 1.0, (3, 0) -> 100.0)
    val (mdp, transitions) = exitGrid(gmdp, exits, 0.5)
    val values            = ValueIteration.sequence(mdp, 40)
    // as in the authors' answer
    (close(values.last((1, 0)), 25.0) && close(values.last((0, 2)), 25.0 / 8)) must beTrue
    convergedAt(values) must_== 6
    val policy = optimalActions(transitions, values.last, 0.5)
    val changes = List(("I", exits, 0.0, 10.0), ("II", exits, 1.0, 1.0),
      ("III", exits.map { case (c, r) => (c, r * r) }, 0.0, 1.0), ("IV", exits, -1.0, 0.0))
    changes.collect {
      case (name, changed, shift, scale) if {
            val (m, t) = exitGrid(gmdp, changed, 0.5, shift, scale)
            optimalActions(t, ValueIteration.sequence(m, 200).last, 0.5) == policy
          } => name
    } must_== List("I", "II", "III")
    // (c) the second grid, with an exit worth x at (0, 0); C = (1, 2)
    List(40.0, 49.0, 50.0, 51.0, 100.0, 200.0, 201.0, 250.0).forall { x =>
      val (m, t)  = exitGrid(gmdp, exits + ((0, 0) -> x), 0.5)
      val vs      = ValueIteration.sequence(m, 60)
      val left    = optimalActions(t, vs.last, 0.5)((1, 2)) == Set("left")
      val settled = convergedAt(vs)
      left == (x > 50) && (settled == 4) == (50 <= x && x <= 200) && settled >= 4
    } must beTrue
  }

  // 4e/17/DLR
  "ch4e17_ex8: where Pacman exits, as the discount, the rewards and the grid change" in {
    val s            = (0, 1)
    val (values, at) = run()
    // (a) as in the authors' answer: up, towards A, with V*(S) = 8 from k = 4, through 0, 4, 8
    (at == "A" && close(values.last(s), 8.0)) must beTrue
    convergedAt(values, Some(s)) must_== 4
    values.map(u => math.round(u(s) * 1e9) / 1e9).distinct.sorted must_== List(0.0, 4.0, 8.0)
    // (b)(i), (ii) exit from B for gamma < 1/4 and for R(A) < 32
    List(0.2, 0.24, 0.26, 0.3).map(g => run(gamma = g)._2) must_== List("B", "B", "A", "A")
    List(16.0, 31.0, 33.0, 64.0).map(r => run(rA = r)._2) must_== List("B", "B", "A", "A")
    // (iii) the changes that stop the exit from A: (B), (D), (E)
    val changes = List(("A", 1.0, 1.0), ("B", 100.0, 1.0), ("C", -1.0, 1.0), ("D", -100.0, 1.0), ("E", 0.0, -1.0),
      ("F", 0.0, 2.0))
    changes.collect { case (name, shift, scale) if run(shift = shift, scale = scale)._2 != "A" => name } must_==
      List("B", "D", "E")
    // (iv) one cell more makes a tie, two make Pacman exit from B: x >= 2
    List(0, 1, 2, 3).map(x => run(extra = x)._2) must_== List("A", "tie", "B", "B")
    // (c) only (D), +1 with gamma = 1, never converges
    List(("A", 100.0, 0.9), ("B", -100.0, 0.9), ("C", -1.0, 1.0), ("D", 1.0, 1.0)).forall {
      case (name, shift, gamma) =>
        val vs = run(iterations = 400, shift = shift, gamma = gamma)._1
        (math.abs(vs.last(s) - vs(vs.size - 2)(s)) > 1e-6) == (name == "D")
    } must beTrue
  }

  // 4e/17/POMC
  "ch4e17_ex11: POMCP on the voicemail POMDP chooses the action of the exact look-ahead" in {
    val random = new Random(11L)
    List(Vector(0.5, 0.5), Vector(0.9, 0.1), Vector(0.1, 0.9)).forall { belief =>
      val particles       = Vector.fill(1000)(draw(belief, random))
      val (action, value) = pomcp(particles, 3, 20000, random)
      val b               = Map(0 -> belief(0), 1 -> belief(1))
      // POMCP chooses the action of the exact look-ahead, and estimates its value
      action == DynamicDecisionNetwork.lookahead(voicemail, b, 3) &&
      math.abs(value - DynamicDecisionNetwork.utility(voicemail, b, 3)) < 1.5
    } must beTrue
  }
}

object Exercises4e17Spec {

  def close(x: Double, y: Double, tolerance: Double = 1e-9): Boolean = math.abs(x - y) <= tolerance

  type Outcomes[S] = List[(Double, S, Double)]

  /** An MDP from transitions(s)(a) = the list of (p, s', r), whose reward is R(s, a, s'); the terminals have no
    * actions.
    */
  def mdpWithRewards[S, A](transitions: Map[S, Map[A, Outcomes[S]]], discount: Double, terminals: List[S] = Nil)
      : MDP[S, A] = new MDP[S, A] {
    private val rewards = for {
      (s, acts)    <- transitions
      (a, out)     <- acts
      (_, s1, r)   <- out
    } yield ((s, a, s1), r)
    val states: List[S]                   = transitions.keys.toList ++ terminals
    val initialState: S                   = states.head
    def actions(s: S): List[A]            = transitions.get(s).fold(List.empty[A])(_.keys.toList)
    def transition(s: S, a: A): List[(S, Double)] = transitions(s)(a).map { case (p, s1, _) => (s1, p) }
    def reward(s: S, a: A, sPrime: S): Double     = rewards((s, a, sPrime))
    val gamma: Double                     = discount
  }

  /** The first k from which V_k stays equal to the last V (in state s, or everywhere). */
  def convergedAt[S](values: List[Map[S, Double]], s: Option[S] = None): Int = {
    val keys = s.fold(values.last.keys.toList)(List(_))
    values.indices.find(k => values.drop(k).forall(u => keys.forall(x => close(u(x), values.last(x))))).get
  }

  def optimalActions[S, A](transitions: Map[S, Map[A, Outcomes[S]]], u: Map[S, Double], gamma: Double): Map[S, Set[A]] =
    transitions.map {
      case (s, acts) =>
        def q(a: A): Double = acts(a).map { case (p, s1, r) => p * (r + gamma * u(s1)) }.sum
        val best            = acts.keys.map(q).max
        (s, acts.keys.filter(a => close(q(a), best)).toSet)
    }

  // Tetris on a 4 x 4 board, with a square and a horizontal domino (pieces of width 1 and 2)
  val (width, height) = (4, 4)
  val pieces          = List(1, 2)

  type Board = Set[(Int, Int)]

  /** The board after the piece falls at column, the lines cleared, and whether the game is over. */
  def drop(board: Board, piece: Int, column: Int): (Board, Int, Boolean) = {
    val columns = column until column + piece
    val base    = columns.map(c => (board.collect { case (x, y) if x == c => y + 1 } + 0).max).max
    if (base >= height) (board, 0, true)
    else {
      val cells = board ++ columns.map(c => (c, base))
      val full  = (0 until height).filter(y => (0 until width).forall(x => cells((x, y))))
      (cells.collect { case (x, y) if !full.contains(y) => (x, y - full.count(_ < y)) }, full.size, false)
    }
  }

  def placements(piece: Int): List[Int] = (0 to width - piece).toList

  def pick[A](xs: List[A], random: Random): A = xs(random.nextInt(xs.size))

  def play(choose: (Board, Int) => Int, random: Random, n: Int): Int = {
    @scala.annotation.tailrec
    def loop(board: Board, k: Int, total: Int): Int =
      if (k == n) total
      else {
        val piece               = pick(pieces, random)
        val (next, lines, over) = drop(board, piece, choose(board, piece))
        if (over) total + lines else loop(next, k + 1, total + lines)
      }
    loop(Set.empty, 0, 0)
  }

  /** UCT for the Tetris MDP: decision nodes are (board, piece), the next piece is the chance outcome, and the
    * rollouts are random.
    */
  def uct(board: Board, piece: Int, random: Random, simulations: Int = 40, depth: Int = 8, c: Double = math.sqrt(2.0))
      : Int = {
    val visits = mutable.Map.empty[(Board, Int), Int]
    val q      = mutable.Map.empty[((Board, Int), Int), (Int, Double)]
    def rollout(start: Board, steps: Int): Int =
      (0 until steps).foldLeft((start, 0, false)) {
        case ((b, total, true), _) => (b, total, true)
        case ((b, total, _), _) =>
          val p                   = pick(pieces, random)
          val (next, lines, over) = drop(b, p, pick(placements(p), random))
          (next, total + lines, over)
      }._2
    def simulate(b: Board, p: Int, steps: Int): Double =
      if (steps == 0) 0.0
      else {
        val node = (b, p)
        if (!visits.contains(node)) {
          visits(node) = 0
          placements(p).foreach(a => q((node, a)) = (0, 0.0))
          val (after, lines, over) = drop(b, p, pick(placements(p), random))
          lines + (if (over) 0.0 else rollout(after, steps - 1).toDouble)
        } else {
          val a = placements(p).maxBy { a =>
            val (n, total) = q((node, a))
            if (n == 0) Double.PositiveInfinity else total / n + c * math.sqrt(math.log(visits(node).toDouble) / n)
          }
          val (after, lines, over) = drop(b, p, a)
          val value                = lines + (if (over) 0.0 else simulate(after, pick(pieces, random), steps - 1))
          visits(node) += 1
          val (n, total) = q((node, a))
          q((node, a)) = (n + 1, total + value)
          value
        }
      }
    (1 to simulations).foreach(_ => simulate(board, piece, depth))
    placements(piece).maxBy(a => q(((board, piece), a))._1)
  }

  /** The MDP of the cube: a move reaches the next cell with probability p, else stays, and reaching the far corner
    * earns 1.
    */
  def cube(n: Int, p: Double, gamma: Double): MDP[(Int, Int, Int), (Int, Int, Int)] = {
    val cells = for {
      x <- (0 to n).toList
      y <- (0 to n).toList
      z <- (0 to n).toList
    } yield (x, y, z)
    val goal  = (n, n, n)
    val steps = List((1, 0, 0), (-1, 0, 0), (0, 1, 0), (0, -1, 0), (0, 0, 1), (0, 0, -1))
    val transitions = cells.filter(_ != goal).map { c =>
      val moves = steps.flatMap { d =>
        val c1 = (c._1 + d._1, c._2 + d._2, c._3 + d._3)
        if (List(c1._1, c1._2, c1._3).forall(x => 0 <= x && x <= n))
          List((d, List((p, c1, if (c1 == goal) 1.0 else 0.0), (1 - p, c, 0.0))))
        else Nil
      }
      // the action (0, 0, 0) stays
      (c, (((0, 0, 0), List((1.0, c, 0.0))) :: moves).toMap)
    }.toMap
    mdpWithRewards(transitions, gamma, List(goal))
  }

  val moves: Map[String, (Int, Int)] = Map("up" -> ((0, 1)), "down" -> ((0, -1)), "left" -> ((-1, 0)), "right" -> ((1, 0)))

  val terminal: (Int, Int) = (-1, -1)

  /** A deterministic grid world: moves into a wall stay, the cells in exits have the action exit, with their reward,
    * to the terminal; every other reward is 0, and the rewards are changed to scale * R + shift.
    */
  def exitGrid(cells: List[(Int, Int)], exits: Map[(Int, Int), Double], gamma: Double, shift: Double = 0.0,
      scale: Double = 1.0): (MDP[(Int, Int), String], Map[(Int, Int), Map[String, Outcomes[(Int, Int)]]]) = {
    val transitions = cells.map { c =>
      val steps = moves.map {
        case (a, (dx, dy)) =>
          val c1 = (c._1 + dx, c._2 + dy)
          (a, List((1.0, if (cells.contains(c1)) c1 else c, shift)))
      }
      (c, steps ++ exits.get(c).map(r => ("exit", List((1.0, terminal, scale * r + shift)))))
    }.toMap
    (mdpWithRewards(transitions, gamma, List(terminal)), transitions)
  }

  val gmdp: List[(Int, Int)] = for {
    x <- (0 until 4).toList
    y <- (0 until 3).toList
    if (x, y) != ((1, 1))
  } yield (x, y)

  /** The grid of the figure: S = (0, 1), A at the end of the top row, B = (1, 0), and extra cells added between
    * C = (1, 2) and A; the values of value iteration, and where the optimal policy from S exits.
    */
  def run(
      extra: Int = 0,
      iterations: Int = 300,
      rA: Double = 64.0,
      gamma: Double = 0.5,
      shift: Double = 0.0,
      scale: Double = 1.0
  ): (List[Map[(Int, Int), Double]], String) = {
    val top                = (0 until 3 + extra).toList.map(x => (x, 2))
    val a                  = top.last
    val (mdp, transitions) = exitGrid(top ++ List((0, 1), (0, 0), (1, 0)), Map(a -> rA, (1, 0) -> 16.0), gamma, shift, scale)
    val values             = ValueIteration.sequence(mdp, iterations)
    val policy             = optimalActions(transitions, values.last, gamma)
    // follow the optimal policy from S, when it is unique
    @scala.annotation.tailrec
    def follow(s: (Int, Int), seen: Set[(Int, Int)]): String =
      if (seen(s) || policy(s).size != 1) (if (policy(s).size > 1) "tie" else "never")
      else if (policy(s).head == "exit") (if (s == a) "A" else "B")
      else follow(transitions(s)(policy(s).head).head._2, seen + s)
    (values, follow((0, 1), Set.empty))
  }

  // [Section 17.4] action 0 saves, 1 deletes and 2 asks; the states are 0 and 1, and so are the percepts
  val tProb: Vector[Vector[Vector[Double]]] = Vector(Vector(Vector(0.65, 0.35), Vector(0.65, 0.35)),
    Vector(Vector(0.65, 0.35), Vector(0.65, 0.35)), Vector(Vector(1.0, 0.0), Vector(0.0, 1.0)))
  val eProb: Vector[Vector[Vector[Double]]] = Vector(Vector(Vector(0.5, 0.5), Vector(0.5, 0.5)),
    Vector(Vector(0.5, 0.5), Vector(0.5, 0.5)), Vector(Vector(0.8, 0.2), Vector(0.3, 0.7)))
  val rewards: Vector[Vector[Double]] = Vector(Vector(5.0, -10.0), Vector(-20.0, 5.0), Vector(-1.0, -1.0))

  val voicemail: DecisionProcess[Int, Int, Int] = new DecisionProcess[Int, Int, Int](
    List(0, 1),
    List(0, 1, 2),
    List(0, 1),
    (s, a) => List(0, 1).map(s1 => (s1, tProb(a)(s)(s1))),
    (e, s1, a) => eProb(a)(s1)(e),
    (s, a) => rewards(a)(s),
    0.95
  )

  def draw(weights: Vector[Double], random: Random): Int = {
    val r = random.nextDouble() * weights.sum
    weights.scanLeft(0.0)(_ + _).tail.indexWhere(r < _) match {
      case -1 => weights.size - 1
      case i  => i
    }
  }

  /** POMCP with the POMDP as a generative model: each simulation samples a state from the particles of the root,
    * and UCT runs over the histories of actions and percepts.
    */
  def pomcp(particles: Vector[Int], depth: Int, simulations: Int, random: Random, c: Double = 30.0): (Int, Double) = {
    val actions = voicemail.actions
    val visits  = mutable.Map.empty[List[(Int, Int)], Int]
    val q       = mutable.Map.empty[(List[(Int, Int)], Int), (Int, Double)]
    def simulate(s: Int, h: List[(Int, Int)], steps: Int): Double =
      if (steps == 0) 0.0
      else {
        if (!visits.contains(h)) {
          visits(h) = 0
          actions.foreach(a => q((h, a)) = (0, 0.0))
        }
        val a = actions.maxBy { a =>
          val (n, total) = q((h, a))
          if (n == 0) Double.PositiveInfinity else total / n + c * math.sqrt(math.log(visits(h).toDouble) / n)
        }
        val s1    = draw(tProb(a)(s), random)
        val o     = draw(eProb(a)(s1), random)
        val value = rewards(a)(s) + voicemail.gamma * simulate(s1, (a, o) :: h, steps - 1)
        visits(h) += 1
        val (n, total) = q((h, a))
        q((h, a)) = (n + 1, total + value)
        value
      }
    (1 to simulations).foreach(_ => simulate(particles(random.nextInt(particles.size)), Nil, depth))
    val best       = actions.maxBy(a => q((Nil, a))._1)
    val (n, total) = q((Nil, best))
    (best, total / n)
  }
}
