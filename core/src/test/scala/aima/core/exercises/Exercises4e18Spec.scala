package aima.core.exercises

import aima.core.multiagent.{BackwardInduction, CooperativeGames, Decision, GameTree, Leaf, StrategicGames}
import aima.core.multiagent.StrategicGames.Payoff
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises new in the 4th edition, chapter 18 (Multiagent Decision Making), of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises4e18Spec extends Specification {
  import Exercises4e18Spec._

  // 4e/18/GLDB
  "ch4e18_ex3: the equilibria and the social welfare of split or steal" in {
    val a = matrix(List(List(50, 0), List(100, 0))) // rows and columns: split, steal
    val b = matrix(List(List(50, 100), List(0, 0)))
    // as in the authors' answer: steal is (weakly) dominant, and every outcome but (split, split) is a Nash
    // equilibrium
    StrategicGames.dominantStrategy(a, strongly = false) must beSome(1)
    StrategicGames.dominantStrategy(b.transpose, strongly = false) must beSome(1)
    StrategicGames.dominantStrategy(a) must beNone
    StrategicGames.pureNashEquilibria(a, b).sorted must_== List((0, 1), (1, 0), (1, 1))
    // every outcome but (steal, steal) maximizes the utilitarian social welfare
    maximizers(a, b, _ + _) must_== List((0, 0), (0, 1), (1, 0))
    // the egalitarian social welfare, the utility of the worse off, is maximized only by (split, split): the
    // authors' answer adds (steal, steal), where both get 0
    maximizers(a, b, math.min) must_== List((0, 0))
  }

  // 4e/18/SWGT
  "ch4e18_ex4: the statements on social welfare that hold on every 2 x 2 game" in {
    val values = List(1.0, 2.0, 3.0)
    val small = columnsHold((for {
      p <- values
      q <- values
      r <- values
      s <- values
      t <- values
      u <- values
      w <- values
      x <- values
    } yield statements(Vector(Vector(p, q), Vector(r, s)), Vector(Vector(t, u), Vector(w, x)))))
    // the statements that hold on every game with payoffs 1..3 are those that hold on random games with real
    // payoffs, and some statements fail
    val random = new Random(4L)
    def randomPayoff(): Payoff = Vector.fill(2, 2)(random.between(0.1, 5.0))
    val real = columnsHold(List.fill(3000)(statements(randomPayoff(), randomPayoff())))
    (small == real && !small.forall(identity)) must beTrue
  }

  // 4e/18/PIRT
  "ch4e18_ex5: the proposal of the fiercest pirate, by backward induction" in {
    // as in the authors' answer, for 5, 4, 3 and 2 pirates
    pirates(5) must_== List(98, 0, 1, 0, 1)
    pirates(4) must_== List(99, 0, 1, 0)
    pirates(3) must_== List(99, 0, 1)
    pirates(2) must_== List(100, 0)
  }

  // 4e/18/FBPK
  "ch4e18_ex6: the mixed strategies of the two zero-sum football games" in {
    val first    = matrix(List(List(65, 80, 85), List(50, 55, 90), List(90, 55, 50), List(85, 80, 65)))
    val solution = StrategicGames.solveZeroSumGame(first)
    // as in the authors' answer: [0.5 LC, 0.5 RC] against [0.5 L, 0.5 R], outcome 75
    close(solution.value, 75.0, 1e-6) must beTrue
    allClose(solution.rowStrategy, Vector(0.5, 0.0, 0.0, 0.5)) must beTrue
    allClose(solution.columnStrategy, Vector(0.5, 0.0, 0.5)) must beTrue
    val second = matrix(List(List(67, 80, 85), List(60, 60, 94), List(94, 60, 60), List(85, 80, 67)))
    val other  = StrategicGames.solveZeroSumGame(second)
    math.round(other.value * 100) / 100.0 must_== 76.19
    // both players use three actions, and the strategies of the authors' answer, rounded to 2 digits, guarantee the
    // value within the rounding
    (other.rowStrategy.count(_ > 1e-6) >= 3 && other.columnStrategy.count(_ > 1e-6) == 3) must beTrue
    val rows    = Vector(0.58, 0.0, 0.19, 0.23)
    val columns = Vector(0.48, 0.04, 0.48)
    second.head.indices.map(j => rows.indices.map(i => rows(i) * second(i)(j)).sum).min must beGreaterThan(other.value - 0.5)
    second.map(row => row.indices.map(j => row(j) * columns(j)).sum).max must beLessThan(other.value + 0.5)
  }

  // 4e/18/XFPS
  "ch4e18_ex7: the normal form of the extensive game, its equilibria and backward induction" in {
    val tree: GameTree[String] = Decision(0, List(
      "A" -> leaf(2, 0),
      "B" -> Decision(1, List("C" -> leaf(3, 1), "D" -> Decision(0, List("E" -> leaf(0, 0), "F" -> leaf(1, 2)))))
    ))
    // the normal form: rows AE, AF, BE, BF, columns C, D
    val (rows, columns) = (List("AE", "AF", "BE", "BF"), List("C", "D"))
    val a = rows.map(r => columns.map(c => play(tree, r, c)(0)).toVector).toVector
    val b = rows.map(r => columns.map(c => play(tree, r, c)(1)).toVector).toVector
    // the equilibria found are exactly the profiles of mutual best responses
    val equilibria = StrategicGames.pureNashEquilibria(a, b)
    pureEquilibria(a, b, equilibria) must beTrue
    // the plan of backward induction is subgame perfect, and gives the payoffs it returns
    val (payoffs, strategy) = BackwardInduction(tree)
    subgamePerfect(tree, strategy, Nil) must beTrue
    payoffs must_== follow(tree, strategy, Nil)
    // and, in the normal form, it is a Nash equilibrium
    val plan = (rows.indexOf(strategy(Nil) + strategy(List("B", "D"))), columns.indexOf(strategy(List("B"))))
    equilibria must contain(plan)
  }

  // 4e/18/XFTP
  "ch4e18_ex8: the veto game, by backward induction" in {
    val u = Map("a" -> leaf(3, 1), "b" -> leaf(2, 2), "c" -> leaf(1, 3))
    val tree: GameTree[String] = Decision(0, List("a", "b", "c").map { veto =>
      veto -> Decision(1, List("a", "b", "c").filter(_ != veto).map(o => o -> u(o)))
    })
    val (payoffs, strategy) = BackwardInduction(tree)
    // as in the authors' answer: veto c, then b, with payoffs (2, 2)
    (strategy(Nil) == "c" && strategy(List("c")) == "b" && payoffs == Vector(2.0, 2.0)) must beTrue
  }

  // 4e/18/PIRI
  "ch4e18_ex9: the game with no pure equilibrium and a uniform mixed one" in {
    val a = matrix(List(List(0, 4, 5), List(5, 0, 4), List(4, 5, 0)))
    val b = matrix(List(List(0, 5, 4), List(4, 0, 5), List(5, 4, 0)))
    pureEquilibria(a, b, StrategicGames.pureNashEquilibria(a, b)) must beTrue
    val equilibria = StrategicGames.mixedNashEquilibria(a, b)
    equilibria must not(beEmpty)
    forall(equilibria) { case (x, y) =>
      // x and y are distributions, each a best response to the other, so that each player is indifferent among the
      // actions it plays
      (x.forall(_ >= -1e-9) && close(x.sum, 1) && y.forall(_ >= -1e-9) && close(y.sum, 1)) must beTrue
      val row    = a.map(r => r.indices.map(j => r(j) * y(j)).sum)
      val column = b.head.indices.map(j => b.indices.map(i => x(i) * b(i)(j)).sum)
      x.indices.filter(x(_) > 1e-9).forall(i => close(row(i), row.max)) must beTrue
      y.indices.filter(y(_) > 1e-9).forall(j => close(column(j), column.max)) must beTrue
      // the value of each player is the expected payoff of the two strategies
      (close(expected(x, a, y), row.max) && close(expected(x, b, y), column.max)) must beTrue
    }
  }

  // 4e/18/TURO
  "ch4e18_ex10: the pure and the mixed equilibria of Turf or Rose" in {
    val a = matrix(List(List(1, 0), List(0, 2))) // Avi, rows and columns: Turf, Rose
    val b = matrix(List(List(5, 0), List(0, 1))) // Bailey
    StrategicGames.pureNashEquilibria(a, b).sorted must_== List((0, 0), (1, 1))
    val mixed = StrategicGames.mixedNashEquilibria(a, b).filter { case (x, _) => 0 < x(0) && x(0) < 1 }
    mixed.size must_== 1
    val (x, y) = mixed.head
    // as in the authors' answer: Avi T with 1/6, Bailey T with 2/3, payoffs 2/3 and 5/6
    (close(x(0), 1.0 / 6) && close(y(0), 2.0 / 3)) must beTrue
    (close(expected(x, a, y), 2.0 / 3) && close(expected(x, b, y), 5.0 / 6)) must beTrue
  }

  // 4e/18/CGNE
  "ch4e18_ex11: the empty cores of the simple games on 3 players" in {
    val players = List(0, 1, 2)
    val grid = for {
      a <- (0 to 6).toList
      b <- (0 to 6 - a).toList
    } yield Map(0 -> a / 6.0, 1 -> b / 6.0, 2 -> (6 - a - b) / 6.0)
    val empties = simpleGames(3).map { v =>
      // isCoreEmpty agrees with a search of the payoff vectors on a grid
      val found = grid.exists(p => CooperativeGames.isInCore(players, v, p))
      (CooperativeGames.isCoreEmpty(players, v) == !found, !found)
    }
    empties.forall(_._1) must beTrue
    empties.count(_._2) must beGreaterThan(0)
  }

  // 4e/18/WVCG
  "ch4e18_ex12: the Shapley values of the weighted voting games, and their cores" in {
    List(
      (13, List(7, 7, 3, 3), List(1.0 / 3, 1.0 / 3, 1.0 / 6, 1.0 / 6)),
      (10, List(3, 3, 3, 3, 1, 1), List.fill(4)(13.0 / 60) ++ List.fill(2)(1.0 / 15))
    ).forall {
      case (q, weights, values) =>
        val players = weights.indices.toList
        val v       = weightedVoting(q, weights)
        val phi     = CooperativeGames.shapleyValue(players, v)
        // as in the authors' answer; the authors' answer does not describe the cores: both are empty, since no
        // player is in every winning coalition
        players.forall(i => close(phi(i), values(i))) && CooperativeGames.isCoreEmpty(players, v) &&
        players.forall(i => v(players.toSet - i) == 1.0)
    } must beTrue
  }

  // 4e/18/CGOT
  "ch4e18_ex13: no weighted voting game on two players is the singleton game" in {
    def singleton(c: Set[Int]): Double = if (c.size == 1) 1.0 else 0.0
    val coalitions = List(Set.empty[Int], Set(0), Set(1), Set(0, 1))
    val range      = (-5 to 5).toList
    // no quota and weights in -5..5 give the singleton game
    (for {
      q  <- range
      w1 <- range
      w2 <- range
    } yield coalitions.exists(c => weightedVoting(q, List(w1, w2))(c) != singleton(c))).forall(identity) must beTrue
  }

  // 4e/18/LOWG
  "ch4e18_ex14: the Shapley values of the landowner and the workers" in {
    val games: List[(Int, Int => Double)] =
      List((3, k => (k * k).toDouble), (4, k => (2 * k).toDouble), (3, k => math.sqrt(k.toDouble)))
    games.forall {
      case (n, f) =>
        val players   = "L" :: (0 until n).toList.map(i => s"w$i")
        val phi       = CooperativeGames.shapleyValue(players, (c: Set[String]) => if (c("L")) f(c.size - 1) else 0.0)
        val landowner = (0 to n).map(f).sum / (n + 1)
        // as in the authors' answer
        close(phi("L"), landowner) && (0 until n).forall(i => close(phi(s"w$i"), (f(n) - landowner) / n))
    } must beTrue
    val phi = CooperativeGames.shapleyValue(List("L", "w0", "w1", "w2"),
      (c: Set[String]) => if (c("L")) math.pow(c.size - 1.0, 2.0) else 0.0)
    (close(phi("L"), 3.5) && math.round(phi("w0") * 1e4) / 1e4 == 1.8333) must beTrue
  }
}

object Exercises4e18Spec {

  def close(x: Double, y: Double, tolerance: Double = 1e-9): Boolean = math.abs(x - y) <= tolerance

  def allClose(xs: Vector[Double], ys: Vector[Double]): Boolean =
    xs.size == ys.size && xs.zip(ys).forall { case (x, y) => math.abs(x - y) <= 1e-6 }

  def matrix(rows: List[List[Int]]): Payoff = rows.map(_.map(_.toDouble).toVector).toVector

  def leaf(a: Int, b: Int): GameTree[Nothing] = Leaf(Vector(a.toDouble, b.toDouble))

  def expected(x: Vector[Double], payoff: Payoff, y: Vector[Double]): Double =
    (for {
      i <- x.indices
      j <- y.indices
    } yield x(i) * payoff(i)(j) * y(j)).sum

  def outcomes(a: Payoff): List[(Int, Int)] =
    for {
      i <- a.indices.toList
      j <- a.head.indices.toList
    } yield (i, j)

  def paretoEfficient(a: Payoff, b: Payoff, o: (Int, Int)): Boolean = {
    val (ao, bo) = (a(o._1)(o._2), b(o._1)(o._2))
    !outcomes(a).exists { case (i, j) => a(i)(j) >= ao && b(i)(j) >= bo && (a(i)(j), b(i)(j)) != ((ao, bo)) }
  }

  def maximizers(a: Payoff, b: Payoff, welfare: (Double, Double) => Double): List[(Int, Int)] = {
    val best = outcomes(a).map { case (i, j) => welfare(a(i)(j), b(i)(j)) }.max
    outcomes(a).filter { case (i, j) => close(welfare(a(i)(j), b(i)(j)), best) }
  }

  /** The truth of the seven statements on the 2 x 2 game (a, b). */
  def statements(a: Payoff, b: Payoff): List[Boolean] = {
    val ne       = StrategicGames.pureNashEquilibria(a, b)
    val d1       = StrategicGames.dominantStrategy(a)
    val d2       = StrategicGames.dominantStrategy(b.transpose)
    val pe       = outcomes(a).filter(paretoEfficient(a, b, _))
    val usw      = maximizers(a, b, _ + _)
    val prod     = maximizers(a, b, _ * _)
    val positive = (a ++ b).flatten.forall(_ > 0)
    List(
      d1.forall(d => ne.forall(_._1 == d)),
      (for (x <- d1; y <- d2) yield ne.contains((x, y))).getOrElse(true),
      ne.forall { case (i, j) => d1.contains(i) && d2.contains(j) },
      usw.forall(pe.contains),
      pe.forall(usw.contains),
      !positive || prod.forall(pe.contains),
      !positive || pe.forall(prod.contains)
    )
  }

  /** For each statement, whether it holds on every game. */
  def columnsHold(rows: List[List[Boolean]]): List[Boolean] = rows.transpose.map(_.forall(identity))

  /** The proposal of the fiercest of n pirates, by backward induction: a pirate votes for it only if it gives him more
    * gold than the next proposal (if he is indifferent he votes against, for the pleasure of throwing the proposer
    * overboard).
    */
  def pirates(n: Int, gold: Int = 100): List[Int] =
    if (n == 1) List(gold)
    else {
      val following = pirates(n - 1, gold)
      val votes     = (n + 1) / 2 - 1
      val bribed    = (1 until n).toList.sortBy(i => following(i - 1)).take(votes)
      val proposal  = (0 until n).map(i => if (bribed.contains(i)) following(i - 1) + 1 else 0)
      proposal.updated(0, gold - proposal.sum).toList
    }

  /** The payoffs of the leaf reached when the two players follow the moves of their strategies, in order. */
  /** The equilibria are exactly the profiles where each player plays a best response. */
  def pureEquilibria(a: Payoff, b: Payoff, equilibria: List[(Int, Int)]): Boolean = {
    val best = outcomes(a).filter { case (i, j) => a(i)(j) == a.map(_(j)).max && b(i)(j) == b(i).max }
    equilibria.distinct.size == equilibria.size && equilibria.toSet == best.toSet
  }

  /** The payoffs of playing strategy from node, reached by history. */
  @scala.annotation.tailrec
  def follow(node: GameTree[String], strategy: Map[List[String], String], history: List[String]): Vector[Double] =
    node match {
      case Leaf(payoffs) => payoffs
      case Decision(_, moves) =>
        val action = strategy(history)
        follow(moves.find(_._1 == action).get._2, strategy, history :+ action)
    }

  /** At each decision node, the action of strategy is a best one for its player. */
  def subgamePerfect(node: GameTree[String], strategy: Map[List[String], String], history: List[String]): Boolean =
    node match {
      case Leaf(_) => true
      case Decision(player, moves) =>
        val value = follow(node, strategy, history)(player)
        moves.exists(_._1 == strategy(history)) && moves.forall { case (action, subtree) =>
          follow(subtree, strategy, history :+ action)(player) <= value &&
          subgamePerfect(subtree, strategy, history :+ action)
        }
    }

  def play(tree: GameTree[String], first: String, second: String): Vector[Double] = {
    @scala.annotation.tailrec
    def walk(node: GameTree[String], moves: Map[Int, List[Char]]): Vector[Double] = node match {
      case Leaf(payoffs) => payoffs
      case Decision(player, choices) =>
        val move = moves(player).head.toString
        walk(choices.find(_._1 == move).get._2, moves.updated(player, moves(player).tail))
    }
    walk(tree, Map(0 -> first.toList, 1 -> second.toList))
  }

  /** Every monotone game on n players with values 0 and 1 and v(N) = 1. */
  def simpleGames(n: Int): List[Set[Int] => Double] = {
    val players    = (0 until n).toList
    val coalitions = (0 to n).toList.flatMap(k => players.combinations(k).map(_.toSet).toList)
    val assignments = coalitions.foldLeft(List(Map.empty[Set[Int], Double])) { (partial, c) =>
      for {
        m   <- partial
        bit <- List(0.0, 1.0)
      } yield m.updated(c, bit)
    }
    assignments.filter { v =>
      v(players.toSet) == 1.0 && v(Set.empty) == 0.0 &&
      coalitions.forall(c => coalitions.forall(d => !c.subsetOf(d) || v(c) <= v(d)))
    }
  }

  def weightedVoting(q: Int, weights: List[Int]): Set[Int] => Double =
    c => if (c.toList.map(weights).sum >= q) 1.0 else 0.0
}
