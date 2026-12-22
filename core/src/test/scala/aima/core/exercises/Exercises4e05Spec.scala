package aima.core.exercises

import aima.core.search.adversarial.{AlphaBetaSearch, Game, MinimaxDecision, MonteCarloTreeSearch, PlayGame, UtilityValue}
import aima.core.search.problems.{TicTacToe, TicTacToeState}
import org.specs2.mutable.Specification

import scala.collection.mutable
import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises new in the 4th edition, chapter 5 (Adversarial Search and Games), of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises4e05Spec extends Specification {
  import Exercises4e05Spec._

  // 4e/5/MMBD
  "ch4e05_ex2: the best-first ordering reaches the fewest evaluated leaves, and it prunes" in {
    List((3, 2), (2, 3)).forall {
      case (b, d) =>
        val counts = allCounts(b, d)
        val random = new Random(2L)
        counts.min < power(b, d) && List.fill(200)(random.shuffle((0 until power(b, d)).toVector)).forall { leaves =>
          evaluatedLeaves(b, d, bestFirst(b, d, leaves)) == counts.min
        }
    } must beTrue
  }

  // 4e/5/MMTD
  "ch4e05_ex3: alpha-beta prunes at most 4 of the 9 leaves of a two-ply tree, and at least none" in {
    val counts = allCounts(3, 2)
    9 - counts.min must_== 4 // as in the authors' answer
    9 - counts.max must_== 0
  }

  // 4e/5/ABTF
  "ch4e05_ex4: alpha-beta and minimax choose the same move, with fewer leaves for some orderings" in {
    val random = new Random(4L)
    List.fill(30)(random.shuffle((0 until 100).toVector).take(9)).forall { leaves =>
      AlphaBetaSearch.alphaBetaSearch[String, Vector[Int], Int](new UniformTree(3, 2, leaves), -1)(Vector.empty) ==
        MinimaxDecision.minMaxDecision[String, Vector[Int], Int](new UniformTree(3, 2, leaves), -1)(Vector.empty)
    } must beTrue
    // the number of evaluated leaves depends on the order of the children
    val counts = allCounts(3, 2).toSet
    counts.size must beGreaterThan(1)
    // and alpha-beta never evaluates more leaves than minimax
    counts.max must beLessThanOrEqualTo(9)
  }

  // 4e/5/MCTG
  "ch4e05_ex6: Monte Carlo tree search does not lose to alpha-beta at tic-tac-toe" in {
    val game      = TicTacToe()
    val random    = new Random(6L)
    val mcts      = MonteCarloTreeSearch.monteCarloTreeSearch[Char, TicTacToeState, (Int, Int)](game, (0, 0), 1000, random)
    val alphaBeta = AlphaBetaSearch.alphaBetaSearch[Char, TicTacToeState, (Int, Int)](game, (0, 0))
    List.fill(2) {
      PlayGame.playGame[Char, TicTacToeState, (Int, Int)](game, List(mcts, alphaBeta)).value >= 0 &&
      PlayGame.playGame[Char, TicTacToeState, (Int, Int)](game, List(alphaBeta, mcts)).value <= 0
    }.forall(identity) must beTrue
  }

  // 4e/5/LIMG
  "ch4e05_ex13: one move for each class of symmetric moves keeps the value and expands fewer states" in {
    val ttt     = TicTacToe()
    val full    = new CountingTicTacToe(false)
    val reduced = new CountingTicTacToe(true)
    val state   = ttt.result(ttt.initialState, (1, 1))
    val move        = AlphaBetaSearch.alphaBetaSearch[Char, TicTacToeState, (Int, Int)](full, (0, 0))(state)
    val reducedMove = AlphaBetaSearch.alphaBetaSearch[Char, TicTacToeState, (Int, Int)](reduced, (0, 0))(state)
    // the same value with fewer expanded states, as in the authors' answer
    val value = tttValue(ttt, mutable.Map.empty) _
    value(ttt.result(state, move)) must_== value(ttt.result(state, reducedMove))
    reduced.expanded must beLessThan(full.expanded)
  }

  // 4e/5/MENA
  "ch4e05_ex14: MENACE never beats the optimal player, and it learns to stop losing" in {
    val game   = TicTacToe()
    val random = new Random(14L)
    val value  = tttValue(game, mutable.Map.empty) _
    val boxes  = mutable.Map.empty[Map[(Int, Int), Char], Array[Int]]

    // the index in state.moves of the move of MENACE, drawn with probability proportional to its beads
    def menaceMove(state: TicTacToeState): Int = {
      val beads = boxes.getOrElseUpdate(state.board, Array.fill(state.moves.size)(4))
      if (beads.forall(_ == 0)) beads.indices.foreach(i => beads(i) = 1) // an empty box is restocked
      val r = random.nextDouble() * beads.sum
      beads.indices.scanLeft(0)((total, i) => total + beads(i)).tail.indexWhere(r < _)
    }

    def optimalMove(state: TicTacToeState): (Int, Int) = {
      val best = state.moves.map(m => value(game.result(state, m))).min
      state.moves.find(m => value(game.result(state, m)) == best).get
    }

    val results = List.fill(2000) {
      var state   = game.initialState
      var history = List.empty[(Map[(Int, Int), Char], Int)]
      while (!game.isTerminalState(state)) {
        val move =
          if (state.toMove == 'X') {
            val i = menaceMove(state)
            history = (state.board, i) :: history
            state.moves(i)
          } else optimalMove(state)
        state = game.result(state, move)
      }
      val outcome = game.utility(state, 'X').value.toInt
      val delta   = if (outcome == 1) 3 else if (outcome == 0) 1 else -1
      history.foreach { case (board, i) => boxes(board)(i) = math.max(0, boxes(board)(i) + delta) }
      outcome
    }
    // MENACE can never beat the optimal opponent, and it learns to stop losing: in the last 200 games it loses at
    // least 10 times less often than in the first 200 (a few losses remain, how many depends on the seed)
    results.max must beLessThanOrEqualTo(0)
    results.take(50).count(_ == -1) must beGreaterThan(0)
    (10 * results.takeRight(200).count(_ == -1)) must beLessThan(results.take(200).count(_ == -1))
  }
}

object Exercises4e05Spec {

  def power(b: Int, d: Int): Int = List.fill(d)(b).product

  /** A tree of branching factor b and depth d whose leaves, left to right, carry the given values; MAX moves first
    * and every utility call is counted.
    */
  final class UniformTree(b: Int, d: Int, leaves: IndexedSeq[Int]) extends Game[String, Vector[Int], Int] {
    var count: Int                                       = 0
    def initialState: Vector[Int]                        = Vector.empty
    def getPlayer(state: Vector[Int]): String            = if (state.size % 2 == 0) "MAX" else "MIN"
    def getActions(state: Vector[Int]): List[Int]        = if (state.size == d) Nil else (0 until b).toList
    def result(state: Vector[Int], action: Int): Vector[Int] = state :+ action
    def isTerminalState(state: Vector[Int]): Boolean     = state.size == d
    def getUtility(state: Vector[Int]): UtilityValue = {
      count += 1
      UtilityValue(leaves(state.foldLeft(0)((index, a) => index * b + a)).toDouble)
    }
  }

  def evaluatedLeaves(b: Int, d: Int, leaves: IndexedSeq[Int]): Int = {
    val game = new UniformTree(b, d, leaves)
    AlphaBetaSearch.alphaBetaSearch[String, Vector[Int], Int](game, -1)(Vector.empty)
    game.count
  }

  /** The leaves evaluated by alpha-beta for every ordering of the leaf values 0, ..., b^d - 1. */
  def countAll(b: Int, d: Int): Vector[Int] =
    (0 until power(b, d)).toVector.permutations.map(p => evaluatedLeaves(b, d, p)).toVector

  lazy val counts32: Vector[Int] = countAll(3, 2)
  lazy val counts23: Vector[Int] = countAll(2, 3)

  def allCounts(b: Int, d: Int): Vector[Int] =
    if ((b, d) == ((3, 2))) counts32 else if ((b, d) == ((2, 3))) counts23 else countAll(b, d)

  /** The same tree with the children of every node sorted best first for the player to move (MAX descending, MIN
    * ascending), as leaf values left to right.
    */
  def bestFirst(b: Int, d: Int, leaves: IndexedSeq[Int]): Vector[Int] = {
    def subtree(depth: Int, offset: Int): (Int, Vector[Int]) =
      if (depth == d) (leaves(offset), Vector(leaves(offset)))
      else {
        val size     = power(b, d - depth - 1)
        val children = (0 until b).toList.map(i => subtree(depth + 1, offset + i * size))
        val sorted   = if (depth % 2 == 0) children.sortBy(-_._1) else children.sortBy(_._1)
        (sorted.head._1, sorted.flatMap(_._2).toVector)
      }
    subtree(0, 0)._2
  }

  val symmetries: List[((Int, Int)) => (Int, Int)] = List(
    p => (p._1, p._2),
    p => (4 - p._1, p._2),
    p => (p._1, 4 - p._2),
    p => (4 - p._1, 4 - p._2),
    p => (p._2, p._1),
    p => (4 - p._2, p._1),
    p => (p._2, 4 - p._1),
    p => (4 - p._2, 4 - p._1)
  )

  /** Tic-tac-toe that counts the expanded states and, if symmetric is set, offers one move for each class of moves
    * that the symmetries of the board make equivalent.
    */
  final class CountingTicTacToe(symmetric: Boolean) extends Game[Char, TicTacToeState, (Int, Int)] {
    private val game                                  = TicTacToe()
    var expanded: Int                                 = 0
    def initialState: TicTacToeState                  = game.initialState
    def getPlayer(state: TicTacToeState): Char        = game.getPlayer(state)
    def isTerminalState(state: TicTacToeState): Boolean = game.isTerminalState(state)
    def getUtility(state: TicTacToeState): UtilityValue = game.getUtility(state)
    override def utility(state: TicTacToeState, player: Char): UtilityValue = game.utility(state, player)
    def result(state: TicTacToeState, action: (Int, Int)): TicTacToeState = game.result(state, action)
    def getActions(state: TicTacToeState): List[(Int, Int)] = {
      expanded += 1
      if (!symmetric) state.moves
      else {
        val fixing = symmetries.filter(s => state.board.forall { case (c, p) => state.board.get(s(c)).contains(p) })
        state.moves
          .foldLeft((List.empty[(Int, Int)], Set.empty[(Int, Int)])) {
            case ((moves, seen), m) => if (seen(m)) (moves, seen) else (m :: moves, seen ++ fixing.map(_(m)))
          }
          ._1
          .reverse
      }
    }
  }

  /** The minimax value of a tic-tac-toe state for X, memoized on the board and the player to move. */
  def tttValue(game: TicTacToe, memo: mutable.Map[(Map[(Int, Int), Char], Char), Double])(state: TicTacToeState): Double =
    memo.get((state.board, state.toMove)) match {
      case Some(v) => v
      case None =>
        val v =
          if (game.isTerminalState(state)) game.utility(state, 'X').value
          else {
            val values = state.moves.map(m => tttValue(game, memo)(game.result(state, m)))
            if (state.toMove == 'X') values.max else values.min
          }
        memo((state.board, state.toMove)) = v
        v
    }
}
