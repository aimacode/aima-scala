package aima.core.exercises

import aima.core.search.adversarial.AlphaBetaCutoffSearch.withEvaluation
import aima.core.search.adversarial.{
  AlphaBetaCutoffSearch,
  AlphaBetaSearch,
  Expectiminimax,
  Game,
  MinimaxDecision,
  PlayGame,
  StochasticGame,
  UtilityValue
}
import aima.core.search.problems.{TicTacToe, TicTacToeState, TwoPlayerGame}
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises of chapter 5 (Adversarial Search) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises05Spec extends Specification {
  import Exercises05Spec._

  // 5-Adversarial-Search/ex_7
  "ch05_ex7: minimax decisions earn MAX at least the minimax value against any MIN policy" in {
    val random = new Random(7L)
    val figure = TwoPlayerGame.impl
    val figureValue = minimaxValue(figure, figure.initialState)
    val figureGames = List.fill(10) {
      val maxPlayer = MinimaxDecision.minMaxDecision(figure, TwoPlayerGame.Action("none"))
      val minPlayer = PlayGame.randomPlayer(figure, TwoPlayerGame.Action("none"), random)
      PlayGame.playGame(figure, List(maxPlayer, minPlayer)).value
    }
    figureValue must beEqualTo(3.0)
    figureGames.forall(_ >= figureValue) must beTrue

    // tic-tac-toe after X in a corner and O in the center, with X to move
    val ticTacToe = new FromState(TicTacToe(), TicTacToe().state('X', List((1, 1)), List((2, 2))))
    val value     = minimaxValue(ticTacToe, ticTacToe.initialState)
    val games = List.fill(5) {
      val maxPlayer = MinimaxDecision.minMaxDecision(ticTacToe, (0, 0))
      val minPlayer = PlayGame.randomPlayer(ticTacToe, (0, 0), random)
      PlayGame.playGame(ticTacToe, List(maxPlayer, minPlayer)).value
    }
    value must beEqualTo(0.0)
    games.forall(_ >= value) must beTrue
  }

  // 5-Adversarial-Search/ex_9
  "ch05_ex9: depth-2 alpha-beta with the X1/X2/O1/O2 evaluation chooses the move of depth-2 minimax" in {
    val game = TicTacToe()
    val positions = List(
      game.initialState,
      game.state('O', List((1, 1)), Nil),
      game.state('X', List((1, 1)), List((2, 2))),
      game.state('X', List((2, 2), (1, 3)), List((1, 1), (3, 1)))
    )
    positions.forall { position =>
      val player   = game.getPlayer(position)
      val cutoff   = (s: TicTacToeState, depth: Int) => depth >= 2 || game.isTerminalState(s)
      val evaluate = (s: TicTacToeState, p: Char) => UtilityValue(evaluation(game, s, p))
      val alphaBeta = withEvaluation(game, (0, 0), cutoff, evaluate)(position)
      val minimax = game.getActions(position).maxBy { a =>
        depthLimitedMinimax(game, game.result(position, a), 1, 2, player)
      }
      alphaBeta == minimax
    } must beTrue
    // on the empty board the center has the highest evaluation after O's best reply
    val twoPlies = (s: TicTacToeState, depth: Int) => depth >= 2 || game.isTerminalState(s)
    val evaluate = (s: TicTacToeState, p: Char) => UtilityValue(evaluation(game, s, p))
    withEvaluation(game, (0, 0), twoPlies, evaluate)(game.initialState) must beEqualTo((2, 2))
    // the twelve positions at depth 2, as in the community answer
    val depth2 = List(
      ((2, 2), (1, 1)) -> 1, ((2, 2), (1, 2)) -> 2,
      ((1, 1), (1, 2)) -> 1, ((1, 1), (1, 3)) -> 0, ((1, 1), (2, 2)) -> -1, ((1, 1), (2, 3)) -> 1, ((1, 1), (3, 3)) -> 0,
      ((1, 2), (1, 1)) -> -1, ((1, 2), (2, 2)) -> -2, ((1, 2), (2, 1)) -> 0, ((1, 2), (3, 1)) -> -1, ((1, 2), (3, 2)) -> 0
    )
    depth2.map { case ((x, o), _) => evaluation(game, game.state('X', List(x), List(o)), 'X') } must
      beEqualTo(depth2.map(_._2.toDouble))
    List((1, 1), (1, 2)).map(a => depthLimitedMinimax(game, game.result(game.initialState, a), 1, 2, 'X')) must
      beEqualTo(List(-1.0, -2.0))
  }

  // 5-Adversarial-Search/ex_20
  "ch05_ex20: a positive linear transformation of the leaves leaves the expectiminimax move unchanged" in {
    val random = new Random(20L)
    List.fill(20) {
      val leaves = (for {
        move   <- List("a", "b", "c")
        chance <- List("L", "H")
        reply  <- List("x", "y")
      } yield (move + chance + reply) -> (random.nextInt(41) - 20).toDouble).toMap
      val p          = 0.1 + 0.8 * random.nextDouble()
      val (a, b)     = (0.5 + 3 * random.nextDouble(), random.nextInt(21) - 10.0)
      val original   = new RandomChanceGame(leaves, p)
      val transposed = new RandomChanceGame(leaves.map { case (k, v) => k -> (a * v + b) }, p)
      val before     = Expectiminimax.expectiminimaxValue(original, "")
      val after      = Expectiminimax.expectiminimaxValue(transposed, "")
      val values = List("a", "b", "c").map { m =>
        List("L" -> p, "H" -> (1 - p)).map { case (c, q) => q * math.min(leaves(m + c + "x"), leaves(m + c + "y")) }.sum
      }
      // with a unique best move, the decision must be the same; the value is transformed as the leaves
      (values.count(_ == values.max) > 1 ||
      Expectiminimax.expectiminimaxDecision(original, "")("") ==
        Expectiminimax.expectiminimaxDecision(transposed, "")("")) && math.abs(after - (a * before + b)) < 1e-9
    }.forall(identity) must beTrue
  }

  import Exercises05Partial._

  // 5-Adversarial-Search/ex_3
  "ch05_ex3: in pursuit-evasion minimax and alpha-beta choose moves of the root value, and on a tree P catches E" in {
    val cyclic = new PursuitEvasion(List("a" -> "b", "b" -> "c", "c" -> "d", "d" -> "a", "b" -> "e", "e" -> "d"), "b", "d", 7)
    // the map of the figure: the path a-b-c-d, with e and f hanging from d
    val figure = List("a" -> "b", "b" -> "c", "c" -> "d", "d" -> "e", "d" -> "f")
    val path   = new PursuitEvasion(figure, "a", "d", 9)
    List(cyclic, path).forall { g =>
      val root = minimaxValue(g, g.initialState)
      val byMinimax   = MinimaxDecision.minMaxDecision(g, "")(g.initialState)
      val byAlphaBeta = AlphaBetaSearch.alphaBetaSearch(g, "")(g.initialState)
      minimaxValue(g, g.result(g.initialState, byMinimax)) == root &&
      minimaxValue(g, g.result(g.initialState, byAlphaBeta)) == root
    } must beTrue
    minimaxValue(path, path.initialState) must beGreaterThan(-10.0)
    // P on b, E on d: the root is worth -4 and P moves to c; cc is -2, de and df are -4, as in the community answer
    val game = new PursuitEvasion(figure, "b", "d", 10)
    minimaxValue(game, game.initialState) must beEqualTo(-4.0)
    MinimaxDecision.minMaxDecision(game, "")(game.initialState) must beEqualTo("c")
    AlphaBetaSearch.alphaBetaSearch(game, "")(game.initialState) must beEqualTo("c")
    minimaxValue(game, Chase("c", "d", pursuerToMove = false, 1)) must beEqualTo(-4.0)
    game.utility(Chase("c", "c", pursuerToMove = true, 2), "P").value must beEqualTo(-2.0)
    minimaxValue(game, Chase("d", "e", pursuerToMove = false, 3)) must beEqualTo(-4.0)
    minimaxValue(game, Chase("d", "f", pursuerToMove = false, 3)) must beEqualTo(-4.0)
  }

  // 5-Adversarial-Search/ex_8
  "ch05_ex8: the line game, solved with its loops, is won by A for even n and lost for odd n" in {
    (3 to 8).forall(n => loopAwareValue(n) == (if (n % 2 == 0) 1 else -1)) must beTrue
    // the backed-up values of the tree for n = 4 (A on a, B on b, whose move), as in the community answer
    val values = loopAwareValues(4)
    List((1, 4, true), (2, 4, false), (2, 3, true)).map(values) must beEqualTo(List(1, 1, 1))
    List((1, 3, false), (1, 2, true), (3, 2, false)).map(values) must beEqualTo(List(-1, -1, -1))
  }

  // 5-Adversarial-Search/ex_10
  "ch05_ex10: with no winning line the game tree of N squares has the sum over k of N!/(N - k)! nodes" in {
    (1 to 6).forall { n =>
      val game = TicTacToe(n, 1, n + 1)
      def nodes(s: TicTacToeState): Long =
        1L + (if (game.isTerminalState(s)) 0L else game.getActions(s).map(a => nodes(game.result(s, a))).sum)
      val expected = (0 to n).map(k => ((n - k + 1) to n).map(_.toLong).product).sum
      nodes(game.initialState) == expected
    } must beTrue
    // as in the community answer
    (1 to 6).toList.map { n =>
      val game = TicTacToe(n, 1, n + 1)
      def nodes(s: TicTacToeState): Long =
        1L + (if (game.isTerminalState(s)) 0L else game.getActions(s).map(a => nodes(game.result(s, a))).sum)
      nodes(game.initialState)
    } must beEqualTo(List(2L, 5L, 16L, 65L, 326L, 1957L))
    // the winning sets {0, 1} and {2, 3} of 5 squares shrink the tree to 262 nodes
    val winning = List(Set(0, 1), Set(2, 3))
    def winningNodes(x: Set[Int], o: Set[Int], xToMove: Boolean): Int =
      if (winning.exists(w => w.subsetOf(x) || w.subsetOf(o)) || x.size + o.size == 5) 1
      else
        1 + (0 until 5).filterNot(q => x(q) || o(q)).map { q =>
          if (xToMove) winningNodes(x + q, o, xToMove = false) else winningNodes(x, o + q, xToMove = true)
        }.sum
    winningNodes(Set.empty, Set.empty, xToMove = true) must beEqualTo(262)
  }

  // 5-Adversarial-Search/ex_2
  "ch05_ex2: the 8-puzzle has 181440 reachable states, and its state space is bipartite" in {
    import aima.core.search.problems.EightPuzzle
    import aima.core.search.problems.EightPuzzle.EightPuzzleProblem
    val puzzle   = new EightPuzzleProblem(EightPuzzle.goal)
    val distance = scala.collection.mutable.HashMap(EightPuzzle.goal -> 0)
    val queue    = scala.collection.mutable.Queue(EightPuzzle.goal)
    while (queue.nonEmpty) {
      val state = queue.dequeue()
      puzzle.actions(state).foreach { a =>
        val child = puzzle.result(state, a)
        if (!distance.contains(child)) {
          distance(child) = distance(state) + 1
          queue.enqueue(child)
        }
      }
    }
    def neighbors(state: Vector[Int]): List[Vector[Int]] = puzzle.actions(state).map(puzzle.result(state, _))
    distance.size must beEqualTo((1 to 9).product / 2) // as in the community answer
    distance.size must beEqualTo(181440) // as in the community answer
    distance.size.toLong * distance.size must beEqualTo(32920473600L) // as in the community answer
    // bipartite, as in the community answer
    distance.forall { case (s, d) => neighbors(s).forall(n => math.abs(distance(n) - d) == 1) } must beTrue
    // as in the community answer
    distance.forall { case (s, d) => d != 2 || neighbors(s).exists(n => distance(n) == 3) } must beTrue
  }

  // 5-Adversarial-Search/ex_15
  "ch05_ex15: with perfect move ordering alpha-beta examines b^ceil(m/2) + b^floor(m/2) - 1 leaves" in {
    // as in the community answer: with perfect move ordering alpha-beta examines b^ceil(m/2) + b^floor(m/2) - 1
    // leaves of a uniform tree of branching b and depth m
    List((2, 3), (3, 4), (3, 5), (4, 4), (2, 8)).forall {
      case (b, m) =>
        val game = new OrderedTree(b, m, new Random((b * 10 + m).toLong))
        val move = AlphaBetaSearch.alphaBetaSearch(game, -1)(game.initialState)
        game.value(Vector(move)) == game.value(Vector.empty) &&
        game.leaves == math.pow(b.toDouble, ((m + 1) / 2).toDouble).toInt + math.pow(b.toDouble, (m / 2).toDouble).toInt - 1
    } must beTrue
  }

  // 5-Adversarial-Search/ex_16
  "ch05_ex16: a transposition table of 1 GB holds 2^26 entries, filled in about 13 seconds of a three-minute search" in {
    // as in the community answer: 16-byte entries in 1 GB, nodes in three minutes, evaluations per disk seek
    val entries = (1L << 30) / 16
    entries must beEqualTo(1L << 26)
    math.round(entries / 1e7 * 10) / 10.0 must beEqualTo(6.7)
    val nodes = 5000000L * 180
    nodes must beEqualTo(900000000L)
    math.round(nodes.toDouble / entries) must beEqualTo(13L)
    10e-3 * 5000000 must beEqualTo(5e4)
    math.round(0.1e-3 * 5000000) must beEqualTo(500L)
  }

  // 5-Adversarial-Search/ex_17
  "ch05_ex17: a transposition table of 2 GB holds 2^27 entries, filled in about 13 seconds of a three-minute search" in {
    // as in the community answer: 16-byte entries in 2 GB, nodes in three minutes, evaluations per disk seek
    val entries = (1L << 31) / 16
    entries must beEqualTo(1L << 27)
    math.round(entries / 1e8 * 100) / 100.0 must beEqualTo(1.34)
    val nodes = 10000000L * 180
    nodes must beEqualTo(1800000000L)
    math.round(nodes.toDouble / entries) must beEqualTo(13L)
    10e-3 * 10000000 must beEqualTo(1e5)
    math.round(0.1e-3 * 10000000) must beEqualTo(1000L)
  }

  // 5-Adversarial-Search/ex_11
  "ch05_ex11: alpha-beta cutoff search backs up the depth-limited minimax value in either move order" in {
    val cases = List(
      (TicTacToe(4, 4, 3), TicTacToe(4, 4, 3).state('X', List((2, 2), (1, 1)), List((2, 3), (4, 4)))),
      (TicTacToe(5, 5, 4), TicTacToe(5, 5, 4).state('O', List((3, 3), (3, 4), (2, 2)), List((1, 1), (4, 4))))
    )
    cases.forall {
      case (game, s) =>
        val player = s.toMove
        val ev     = boardEvaluation(player)
        def value(state: TicTacToeState, depth: Int): Double =
          if (depth > 2 || game.isTerminalState(state)) ev(state)
          else {
            val vs = game.getActions(state).map(a => value(game.result(state, a), depth + 1))
            if (state.toMove == player) vs.max else vs.min
          }
        val root = game.getActions(s).map(a => value(game.result(s, a), 1)).max
        List[Game[Char, TicTacToeState, (Int, Int)]](game, new ReversedMoves(game)).forall { g =>
          val chosen = AlphaBetaCutoffSearch.withEvaluation(
            g,
            (0, 0),
            AlphaBetaCutoffSearch.depthCutoff(g, 2),
            (st: TicTacToeState, _: Char) => UtilityValue(ev(st))
          )(s)
          value(game.result(s, chosen), 1) == root
        }
    } must beTrue
  }

  // 5-Adversarial-Search/ex_18
  "ch05_ex18: expectiminimax on the small chance tree, and pruning with bounded leaves" in {
    def half(a: ChanceNode, b: ChanceNode): ChanceNode = Chance(List(0.5 -> a, 0.5 -> b))
    val tree = MaxNode(
      List(
        half(MinNode(List(Leaf(2), Leaf(2))), MinNode(List(Leaf(1), Leaf(2)))),
        half(MinNode(List(Leaf(0), Leaf(2))), MinNode(List(Leaf(-1), Leaf(0))))
      )
    )
    val values = tree.children.map(expectedValue)
    Expectiminimax.expectiminimaxDecision(ChanceTreeGame, -1)(tree) must beEqualTo(values.indexOf(values.max))
    val free    = new Counter
    val bounded = new Counter
    star1(tree, Double.NegativeInfinity, Double.PositiveInfinity, Double.NegativeInfinity, Double.PositiveInfinity, free) must
      beEqualTo(expectedValue(tree))
    star1(tree, Double.NegativeInfinity, Double.PositiveInfinity, -2, 2, bounded) must beEqualTo(expectedValue(tree))
    free.leaves must beEqualTo(7)
    bounded.leaves must beLessThan(7)
    // as in the community answer: the internal values, and the leaves 6, 7 and 8 pruned (the leaves are searched
    // from left to right, so the 5 evaluated are the first 5)
    tree.children.flatMap {
      case Chance(outcomes) => outcomes.map(o => expectedValue(o._2))
      case _                => Nil
    } must beEqualTo(List(2.0, 1.0, 0.0, -1.0))
    values must beEqualTo(List(1.5, -0.5))
    bounded.leaves must beEqualTo(5)
  }

  // 5-Adversarial-Search/ex_19
  "ch05_ex19: *-alpha-beta returns the expectiminimax value, evaluating no more leaves" in {
    val random = new Random(19L)
    List.fill(20) {
      val tree   = randomChanceTree(random)
      val full   = new Counter
      val pruned = new Counter
      val exact  = star1(tree, Double.NegativeInfinity, Double.PositiveInfinity, Double.NegativeInfinity, Double.PositiveInfinity, full)
      val approx = star1(tree, Double.NegativeInfinity, Double.PositiveInfinity, -1, 1, pruned)
      math.abs(exact - expectedValue(tree)) < 1e-12 && math.abs(approx - exact) < 1e-12 && pruned.leaves <= full.leaves
    }.forall(b => b) must beTrue
  }
}

object Exercises05Spec {

  /** A game that starts from a given state of another game. */
  final class FromState[P, S, A](game: Game[P, S, A], start: S) extends Game[P, S, A] {
    def initialState: S                                  = start
    def getPlayer(state: S): P                           = game.getPlayer(state)
    def getActions(state: S): List[A]                    = game.getActions(state)
    def result(state: S, action: A): S                   = game.result(state, action)
    def isTerminalState(state: S): Boolean               = game.isTerminalState(state)
    def getUtility(state: S): UtilityValue               = game.getUtility(state)
    override def utility(state: S, player: P): UtilityValue = game.utility(state, player)
  }

  /** The minimax value of a state for the player to move at the initial state of the game. */
  def minimaxValue[P, S, A](game: Game[P, S, A], state: S): Double = {
    val max = game.getPlayer(game.initialState)
    def value(s: S): Double =
      if (game.isTerminalState(s)) game.utility(s, max).value
      else {
        val values = game.getActions(s).map(a => value(game.result(s, a)))
        if (game.getPlayer(s) == max) values.max else values.min
      }
    value(state)
  }

  /** 3 X2 + X1 - (3 O2 + O1), with Xn the lines with n marks of the player and none of the opponent. */
  def evaluation(game: TicTacToe, state: TicTacToeState, player: Char): Double =
    if (game.isTerminalState(state)) 100.0 * game.utility(state, player).value
    else {
      val opponent = if (player == 'X') 'O' else 'X'
      val lines = (1 to 3).toList.map(x => (1 to 3).toList.map(y => (x, y))) ++
        (1 to 3).toList.map(y => (1 to 3).toList.map(x => (x, y))) ++
        List((1 to 3).toList.map(i => (i, i)), (1 to 3).toList.map(i => (i, 4 - i)))
      def count(mark: Char, other: Char, n: Int): Int =
        lines.count { line =>
          val marks = line.flatMap(state.board.get)
          marks.count(_ == mark) == n && !marks.contains(other)
        }
      (3 * count(player, opponent, 2) + count(player, opponent, 1) -
        (3 * count(opponent, player, 2) + count(opponent, player, 1))).toDouble
    }

  /** Minimax that evaluates the states at the given depth for the given player. */
  def depthLimitedMinimax(game: TicTacToe, state: TicTacToeState, depth: Int, limit: Int, player: Char): Double =
    if (depth >= limit || game.isTerminalState(state)) evaluation(game, state, player)
    else {
      val values = game.getActions(state).map(a => depthLimitedMinimax(game, game.result(state, a), depth + 1, limit, player))
      if (game.getPlayer(state) == player) values.max else values.min
    }

  /**
   * MAX moves a, b or c to a chance node, whose roll is L with probability p and H otherwise, then MIN moves x or
   * y to a leaf. The states are the moves made so far, e.g. "aLx".
   */
  final class RandomChanceGame(leaves: Map[String, Double], p: Double)
      extends StochasticGame[String, String, String, String] {
    def initialState: String             = ""
    def getPlayer(state: String): String = if (state.length == 2) "MIN" else "MAX"
    def getActions(state: String): List[String] = state.length match {
      case 0 => List("a", "b", "c")
      case 2 => List("x", "y")
      case _ => Nil
    }
    def result(state: String, action: String): String = state + action
    def isTerminalState(state: String): Boolean        = leaves.contains(state)
    def getUtility(state: String): UtilityValue        = UtilityValue(leaves.getOrElse(state, 0.0))
    override def utility(state: String, player: String): UtilityValue =
      UtilityValue(if (player == "MAX") getUtility(state).value else -getUtility(state).value)
    def chances(state: String): List[String]           = List("L", "H")
    def outcome(state: String, chance: String): String = state + chance
    def probability(chance: String): Double            = if (chance == "L") p else 1 - p
  }
}

/** The games and the algorithms of the exercises of chapter 5 that the library does not have. */
object Exercises05Partial {

  final case class Chase(p: String, e: String, pursuerToMove: Boolean, depth: Int)

  /** Pursuit-evasion on an undirected map of unit roads: P moves first, and the game ends when P reaches E, with
    * payoff to P minus the number of moves, or after maxDepth moves, with payoff -(maxDepth + 1).
    */
  final class PursuitEvasion(edges: List[(String, String)], p: String, e: String, maxDepth: Int)
      extends Game[String, Chase, String] {
    private val neighbors: Map[String, List[String]] =
      (edges ++ edges.map(_.swap)).groupMap(_._1)(_._2)
    def initialState: Chase             = Chase(p, e, pursuerToMove = true, 0)
    def getPlayer(state: Chase): String = if (state.pursuerToMove) "P" else "E"
    def getActions(state: Chase): List[String] =
      if (isTerminalState(state)) Nil else neighbors(if (state.pursuerToMove) state.p else state.e)
    def result(state: Chase, action: String): Chase =
      if (state.pursuerToMove) state.copy(p = action, pursuerToMove = false, depth = state.depth + 1)
      else state.copy(e = action, pursuerToMove = true, depth = state.depth + 1)
    def isTerminalState(state: Chase): Boolean = state.p == state.e || state.depth >= maxDepth
    def getUtility(state: Chase): UtilityValue =
      UtilityValue(if (state.p == state.e) -state.depth.toDouble else -(maxDepth + 1).toDouble)
    override def utility(state: Chase, player: String): UtilityValue =
      if (player == "P") getUtility(state) else UtilityValue(-getUtility(state).value)
  }

  /** The line of n squares: A starts on 1 and B on n, each moves to a neighboring square, jumping over the other if
    * it is there; A wins on reaching n and B on reaching 1. The value to A of every state is found backwards from
    * the end states; the states never resolved are draws by endless play.
    */
  def loopAwareValue(n: Int): Int = loopAwareValues(n).getOrElse((1, n, true), 0)

  /** The values to A of the resolved states (a, b, whether A moves) of the line game of n squares. */
  def loopAwareValues(n: Int): Map[(Int, Int, Boolean), Int] = {
    final case class Line(a: Int, b: Int, aToMove: Boolean)
    def terminal(s: Line): Boolean = s.a == n || s.b == 1
    def moves(s: Line): List[Line] =
      if (terminal(s)) Nil
      else {
        val (me, other) = if (s.aToMove) (s.a, s.b) else (s.b, s.a)
        List(-1, 1).flatMap { d =>
          val to = if (me + d == other) me + 2 * d else me + d
          if (to >= 1 && to <= n) List(if (s.aToMove) Line(to, s.b, aToMove = false) else Line(s.a, to, aToMove = true))
          else Nil
        }
      }
    @scala.annotation.tailrec
    def explore(stack: List[Line], seen: Set[Line]): Set[Line] = stack match {
      case Nil                            => seen
      case s :: rest if seen.contains(s) => explore(rest, seen)
      case s :: rest                      => explore(moves(s) ++ rest, seen + s)
    }
    val start  = Line(1, n, aToMove = true)
    val states = explore(List(start), Set.empty)
    @scala.annotation.tailrec
    def solve(value: Map[Line, Int]): Map[Line, Int] = {
      val resolved = states.filterNot(value.contains).flatMap { s =>
        val vs   = moves(s).map(value.get)
        val good = if (s.aToMove) 1 else -1
        if (vs.contains(Some(good))) Some(s -> good)
        else if (vs.forall(_.contains(-good))) Some(s -> -good)
        else None
      }
      if (resolved.isEmpty) value else solve(value ++ resolved)
    }
    solve(states.filter(terminal).map(s => s -> (if (s.a == n) 1 else -1)).toMap).map {
      case (s, v) => (s.a, s.b, s.aToMove) -> v
    }
  }

  /** A uniform game tree of branching b and depth m with random leaves, whose moves are tried best first; it counts
    * the leaves evaluated.
    */
  final class OrderedTree(b: Int, m: Int, random: Random) extends Game[String, Vector[Int], Int] {
    var leaves: Int = 0
    val value: scala.collection.mutable.Map[Vector[Int], Double] = scala.collection.mutable.Map.empty
    private val order = scala.collection.mutable.Map.empty[Vector[Int], List[Int]]
    private def build(path: Vector[Int]): Double =
      if (path.size == m) {
        value(path) = random.nextDouble()
        value(path)
      } else {
        val vals = (0 until b).map(i => build(path :+ i))
        val max  = path.size % 2 == 0
        value(path) = if (max) vals.max else vals.min
        order(path) = (0 until b).toList.sortBy(i => if (max) -vals(i) else vals(i))
        value(path)
      }
    build(Vector.empty)
    def initialState: Vector[Int]                          = Vector.empty
    def getPlayer(state: Vector[Int]): String              = if (state.size % 2 == 0) "MAX" else "MIN"
    def getActions(state: Vector[Int]): List[Int]          = if (state.size < m) order(state) else Nil
    def result(state: Vector[Int], action: Int): Vector[Int] = state :+ action
    def isTerminalState(state: Vector[Int]): Boolean       = state.size == m
    def getUtility(state: Vector[Int]): UtilityValue = {
      leaves += 1
      UtilityValue(value(state))
    }
  }

  /** An evaluation that weighs every mark by its square, positive for the player's marks. */
  def boardEvaluation(player: Char): TicTacToeState => Double = s =>
    if (s.utility != 0) 100.0 * (if (player == 'X') s.utility else -s.utility)
    else s.board.toList.map { case ((x, y), mark) => ((x * 7 + y * 3) % 5) * (if (mark == player) 1 else -1) }.sum.toDouble

  /** The same game with the moves tried in the opposite order. */
  final class ReversedMoves(game: TicTacToe) extends Game[Char, TicTacToeState, (Int, Int)] {
    def initialState: TicTacToeState                                       = game.initialState
    def getPlayer(state: TicTacToeState): Char                             = game.getPlayer(state)
    def getActions(state: TicTacToeState): List[(Int, Int)]                = game.getActions(state).reverse
    def result(state: TicTacToeState, action: (Int, Int)): TicTacToeState  = game.result(state, action)
    def isTerminalState(state: TicTacToeState): Boolean                    = game.isTerminalState(state)
    def getUtility(state: TicTacToeState): UtilityValue                    = game.getUtility(state)
    override def utility(state: TicTacToeState, player: Char): UtilityValue = game.utility(state, player)
  }

  /** An explicit game tree with chance nodes: the leaves hold the value to MAX. */
  sealed trait ChanceNode
  final case class Leaf(value: Double)                          extends ChanceNode
  final case class Chance(outcomes: List[(Double, ChanceNode)]) extends ChanceNode
  final case class MaxNode(children: List[ChanceNode])          extends ChanceNode
  final case class MinNode(children: List[ChanceNode])          extends ChanceNode

  object ChanceTreeGame extends StochasticGame[String, ChanceNode, Int, (Double, ChanceNode)] {
    def initialState: ChanceNode = Leaf(0)
    def getPlayer(state: ChanceNode): String = state match {
      case _: MinNode => "MIN"
      case _          => "MAX"
    }
    def getActions(state: ChanceNode): List[Int] = state match {
      case MaxNode(children) => children.indices.toList
      case MinNode(children) => children.indices.toList
      case _                 => Nil
    }
    def result(state: ChanceNode, action: Int): ChanceNode = state match {
      case MaxNode(children) => children(action)
      case MinNode(children) => children(action)
      case _                 => state
    }
    def isTerminalState(state: ChanceNode): Boolean = state match {
      case _: Leaf => true
      case _       => false
    }
    def getUtility(state: ChanceNode): UtilityValue = state match {
      case Leaf(v) => UtilityValue(v)
      case _       => UtilityValue(0)
    }
    override def utility(state: ChanceNode, player: String): UtilityValue =
      if (player == "MAX") getUtility(state) else UtilityValue(-getUtility(state).value)
    def chances(state: ChanceNode): List[(Double, ChanceNode)] = state match {
      case Chance(outcomes) => outcomes
      case _                => Nil
    }
    def outcome(state: ChanceNode, chance: (Double, ChanceNode)): ChanceNode = chance._2
    def probability(chance: (Double, ChanceNode)): Double                  = chance._1
  }

  def expectedValue(node: ChanceNode): Double = node match {
    case Leaf(v)           => v
    case Chance(outcomes)  => outcomes.map { case (p, c) => p * expectedValue(c) }.sum
    case MaxNode(children) => children.map(expectedValue).max
    case MinNode(children) => children.map(expectedValue).min
  }

  final class Counter {
    var leaves: Int = 0
  }

  /** *-alpha-beta (Ballard's Star1): expectiminimax with alpha-beta windows carried through the chance nodes by the
    * bounds [low, high] of the leaves; the counter counts the leaves evaluated.
    */
  def star1(node: ChanceNode, alpha: Double, beta: Double, low: Double, high: Double, counter: Counter): Double =
    node match {
      case Leaf(v) =>
        counter.leaves += 1
        v
      case MaxNode(children) =>
        children.foldLeft((Double.NegativeInfinity, false)) {
          case ((v, true), _) => (v, true)
          case ((v, false), c) =>
            val w = math.max(v, star1(c, math.max(alpha, v), beta, low, high, counter))
            (w, w >= beta)
        }._1
      case MinNode(children) =>
        children.foldLeft((Double.PositiveInfinity, false)) {
          case ((v, true), _) => (v, true)
          case ((v, false), c) =>
            val w = math.min(v, star1(c, alpha, math.min(beta, v), low, high, counter))
            (w, w <= alpha)
        }._1
      case Chance(outcomes) =>
        def rest(r: Double, x: Double): Double = if (r == 0) 0 else r * x
        @scala.annotation.tailrec
        def loop(remaining: List[(Double, ChanceNode)], a: Double): Double = remaining match {
          case Nil => a
          case (p, c) :: tail =>
            val r  = tail.map(_._1).sum
            val lo = (alpha - a - rest(r, high)) / p
            val hi = (beta - a - rest(r, low)) / p
            val a2 = a + p * star1(c, math.max(lo, low), math.min(hi, high), low, high, counter)
            if (a2 + rest(r, high) <= alpha) a2 + rest(r, high)
            else if (a2 + rest(r, low) >= beta) a2 + rest(r, low)
            else loop(tail, a2)
        }
        loop(outcomes, 0.0)
    }

  /** MAX over chance nodes over MIN over chance nodes over leaves in [-1, 1]. */
  def randomChanceTree(random: Random): ChanceNode = {
    def probabilities(): (Double, Double) = {
      val (w1, w2) = (random.nextDouble() + 0.1, random.nextDouble() + 0.1)
      (w1 / (w1 + w2), w2 / (w1 + w2))
    }
    def chance(make: () => ChanceNode): ChanceNode = {
      val (p, q) = probabilities()
      Chance(List(p -> make(), q -> make()))
    }
    def leaf(): ChanceNode = Leaf(math.round((random.nextDouble() * 2 - 1) * 100) / 100.0)
    def min(): ChanceNode  = MinNode(List.fill(3)(chance(() => leaf())))
    MaxNode(List.fill(3)(chance(() => min())))
  }
}
