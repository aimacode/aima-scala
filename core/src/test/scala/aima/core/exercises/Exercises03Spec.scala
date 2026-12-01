package aima.core.exercises

import aima.core.search.{CostNode, HeuristicsNode, Problem, StateNode}
import aima.core.search.informed.{
  AStarSearch,
  GreedyBestFirstSearch,
  RecursiveBestFirstSearch,
  Solution => RBFSSolution
}
import aima.core.search.problems.EightPuzzle.{EightPuzzleProblem, Move, NoMove, isSolvable, manhattanDistance}
import aima.core.search.problems.{EightPuzzle, GridProblem, TravelingSalesmanProblem}
import aima.core.search.problems.PourProblem.{NoPour, PourAction, WaterJugsProblem}
import aima.core.search.problems.Romania._
import aima.core.search.uninformed.{
  BreadthFirstSearch,
  DepthFirstGraphSearch,
  DepthLimitedTreeSearch,
  IterativeDeepeningSearch,
  UniformCostSearch,
  Solution => DLSSolution
}
import org.specs2.mutable.Specification

import scala.collection.mutable
import scala.math.Ordering.Double.TotalOrdering
import scala.reflect.{ClassTag, classTag}
import scala.util.{Random, Success}

/**
 * Tests of the exercises of chapter 3 (Solving Problems by Searching) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises03Spec extends Specification {
  import Exercises03Spec._

  // 3-Solving-Problems-By-Searching/ex_6
  "ch03_ex6: the inversion parity decides which 8-puzzle states are reachable, half of the 9! states" in {
    distancesFromGoal.size must beEqualTo((1 to 9).product / 2)
    val random = new Random(6L)
    val sample = List.fill(500)(random.shuffle((0 to 8).toVector))
    sample.forall(state => isSolvable(state) == distancesFromGoal.contains(state)) must beTrue
    sample.exists(state => !isSolvable(state)) must beTrue
  }

  // 3-Solving-Problems-By-Searching/ex_18
  "ch03_ex18: breadth-first, depth-limited and iterative deepening search find 1-2-5-11 in the binary state space" in {
    val path = List("L", "R", "R")
    val bfsProblem = new BinaryTree(11)
    intBFS.search(bfsProblem, "") must beSome(path)
    bfsProblem.expanded.toList must beEqualTo((1 to 10).toList)
    intDLS.search(new BinaryTree(11), 3, "") must beEqualTo(Success(DLSSolution(path)))
    intIDS.search(new BinaryTree(11), "") must beEqualTo(Success(DLSSolution(path)))
  }

  // 3-Solving-Problems-By-Searching/ex_26
  "ch03_ex26: RBFS and A* with the Manhattan distance find solutions of equal cost on random 8-puzzles" in {
    val random = new Random(26L)
    val instances = List.fill(8)(randomWalk(random, 14))
    instances.map { state =>
      val problem = new EightPuzzleProblem(state)
      val aStar   = puzzleAStar.search(problem, manhattanDistance(EightPuzzle.goal), NoMove).map(_.size)
      val rbfs = puzzleRBFS.search(problem, NoMove, (n: HeuristicsNode[Vector[Int], Move]) =>
        manhattanDistance(EightPuzzle.goal)(n.state)) match {
        case solution: RBFSSolution[Move] @unchecked => Some(solution.actions.size)
        case _                                       => None
      }
      (aStar, rbfs)
    }.forall { case (a, r) => a.isDefined && a == r } must beTrue
  }

  // 3-Solving-Problems-By-Searching/ex_27
  "ch03_ex27: A* from Lugoj to Bucharest finds the uniform-cost path, with nondecreasing f on expansion" in {
    val problem = new RecordingProblem(new RomaniaRoadProblem(In(Lugoj), In(Bucharest)))
    val aStar   = romaniaAStar.search(problem, straightLine, NoAction)
    val ucs     = romaniaUCS.search(new RomaniaRoadProblem(In(Lugoj), In(Bucharest)), NoAction)
    aStar.map(pathCost(problem, _)) must beEqualTo(ucs.map(pathCost(problem, _)))
    aStar.map(pathCost(problem, _)) must beSome(roadDistances(Lugoj)(Bucharest))
    val fValues = problem.expanded.toList.distinct.map(state => roadDistances(Lugoj)(city(state)) + straightLine(state))
    fValues.zip(fValues.drop(1)).forall { case (f1, f2) => f1 <= f2 } must beTrue
  }

  // 3-Solving-Problems-By-Searching/ex_29
  "ch03_ex29: A* graph search without reopening returns a costlier path with an admissible inconsistent h" in {
    val h: String => Double = Map("S" -> 0.0, "A" -> 5.0, "B" -> 0.0, "G" -> 0.0)
    val trueCost            = Map("S" -> 7, "A" -> 5, "B" -> 4, "G" -> 0)
    trueCost.forall { case (s, c) => h(s) <= c } must beTrue
    val violated = List("S", "A").exists(n => smallGraph(n).exists { case (s, c) => h(n) > c + h(s) })
    violated must beTrue
    val problem = new GraphProblem("S", "G", smallGraph)
    val ucs     = stringUCS.search(problem, "").map(pathCost(problem, _))
    ucs must beSome(7)
    aStarWithClosedSet(smallGraph, h, "S", "G") must beSome(8)
    // the A* of the library reopens a state reached by a cheaper path, so it stays optimal
    stringAStar.search(problem, h, "").map(pathCost(problem, _)) must beEqualTo(ucs)
  }

  // 3-Solving-Problems-By-Searching/ex_32
  "ch03_ex32: on an open grid A* with the Manhattan distance expands only the bounding rectangle" in {
    val grid    = new GridProblem((20, 20), (25, 23), 41, 41)
    val problem = new RecordingProblem(grid)
    val moves   = gridAStar.search(problem, grid.manhattanDistance, "")
    moves.map(_.size) must beSome(8)
    moves.map(_.size) must beEqualTo(gridBFS.search(grid, "").map(_.size))
    problem.expanded.forall { case (x, y) => x >= 20 && x <= 25 && y >= 20 && y <= 23 } must beTrue
  }

  // 3-Solving-Problems-By-Searching/ex_35
  "ch03_ex35: greedy best-first search between Iasi and Fagaras, against uniform-cost search" in {
    def towards(target: City): RomaniaState => Double = {
      case In(c) =>
        val (x1, y1) = locations(c)
        val (x2, y2) = locations(target)
        math.hypot((x1 - x2).toDouble, (y1 - y2).toDouble)
    }
    val forward  = new RecordingProblem(new RomaniaRoadProblem(In(Iasi), In(Fagaras)))
    val backward = new RomaniaRoadProblem(In(Fagaras), In(Iasi))
    val greedyForward  = romaniaGreedy.search(forward, towards(Fagaras), NoAction).map(pathCost(forward, _))
    val greedyBackward = romaniaGreedy.search(backward, towards(Iasi), NoAction).map(pathCost(backward, _))
    // Neamt looks closest to Fagaras but is a dead end: a tree search would oscillate between Iasi and Neamt
    forward.expanded.take(2).toList must beEqualTo(List(In(Iasi), In(Neamt)))
    roadsFromCity(Neamt).map(_.to) must beEqualTo(List(Iasi))
    greedyForward must beSome(roadDistances(Iasi)(Fagaras))
    greedyBackward.exists(_ >= roadDistances(Fagaras)(Iasi)) must beTrue
    romaniaUCS.search(backward, NoAction).map(pathCost(backward, _)) must beSome(roadDistances(Fagaras)(Iasi))
  }

  // 3-Solving-Problems-By-Searching/ex_36
  "ch03_ex36: A* with twice the Manhattan distance stays within the maximal overestimate of the optimum" in {
    val h: Vector[Int] => Double = state => 2 * manhattanDistance(EightPuzzle.goal)(state)
    val overestimate             = distancesFromGoal.map { case (state, d) => h(state) - d }.max
    val random                   = new Random(36L)
    val hard = Iterator
      .continually(random.shuffle((0 to 8).toVector))
      .filter(state => distancesFromGoal.get(state).exists(_ >= 20))
      .take(30)
      .toList
    val costs = hard.map { state =>
      (distancesFromGoal(state), puzzleAStar.search(new EightPuzzleProblem(state), h, NoMove).map(_.size))
    }
    costs.forall { case (optimum, cost) => cost.exists(c => c >= optimum && c <= optimum + overestimate) } must beTrue
    costs.exists { case (optimum, cost) => cost.exists(_ > optimum) } must beTrue
  }

  // 3-Solving-Problems-By-Searching/ex_37
  "ch03_ex37: the straight-line distance is consistent and admissible, and an admissible h can be inconsistent" in {
    def consistent(h: City => Double): Boolean =
      roadsFromCity.values.flatten.forall(road => h(road.from) <= road.cost + h(road.to))
    def admissible(h: City => Double): Boolean =
      roadsFromCity.keys.forall(c => h(c) <= roadDistances(c)(Bucharest).toDouble)
    val sld: City => Double = straightLineDistanceToBucharest
    val lowered: City => Double = straightLineDistanceToBucharest.updated(Pitesti, 0.0)
    consistent(sld) must beTrue
    admissible(sld) must beTrue
    admissible(lowered) must beTrue
    consistent(lowered) must beFalse
  }
  // 3-Solving-Problems-By-Searching/ex_8
  "ch03_ex8: breadth-first search measures exactly 1 gallon with jugs of 12, 8 and 3 gallons" in {
    val problem = new WaterJugsProblem(Vector(0, 0, 0), Set(1), Vector(12, 8, 3))
    val plan    = jugsBFS.search(problem, NoPour)
    plan.map(_.foldLeft(problem.initialState)(problem.result).contains(1)) must beSome(true)
  }

  // 3-Solving-Problems-By-Searching/ex_11
  "ch03_ex11: missionaries and cannibals take 11 safe crossings, with breadth-first and uniform-cost search" in {
    val problem = new MissionariesAndCannibals
    val plan    = crossingBFS.search(problem, (0, 0))
    plan.map(_.size) must beSome(11)
    val states = plan.toList.flatMap(_.scanLeft(problem.initialState)(problem.result))
    states.forall(problem.safe) must beTrue
    states.lastOption must beSome((0, 0, 0))
    crossingUCS.search(problem, (0, 0)).map(_.size) must beSome(11)
  }

  // 3-Solving-Problems-By-Searching/ex_17
  "ch03_ex17: A* with h = 0 finds 8-puzzle solutions as short as with the Manhattan distance" in {
    val random = new Random(17L)
    List.fill(5)(randomWalk(random, 12)).forall { state =>
      val problem = new EightPuzzleProblem(state)
      puzzleAStar.search(problem, (_: Vector[Int]) => 0.0, NoMove).map(_.size) ==
        puzzleAStar.search(problem, manhattanDistance(EightPuzzle.goal), NoMove).map(_.size)
    } must beTrue
  }

  // 3-Solving-Problems-By-Searching/ex_22
  "ch03_ex22: on a chain iterative deepening expands n(n + 1)/2 nodes and depth-first search n" in {
    val n   = 30
    val ids = new RecordingProblem(new Chain(n))
    intIDS.search(ids, "") must beEqualTo(Success(DLSSolution(List.fill(n)("next"))))
    ids.expanded.size must beEqualTo(n * (n + 1) / 2)
    val dfs = new RecordingProblem(new Chain(n))
    intDFS.search(dfs, "").map(_.size) must beSome(n)
    dfs.expanded.size must beEqualTo(n)
  }

  // 3-Solving-Problems-By-Searching/ex_31
  "ch03_ex31: the heuristic path algorithm is uniform-cost search for w = 0 and A* for w = 1" in {
    def pathAlgorithm(w: Double, from: City): Option[Int] =
      romaniaAStar
        .bestFirstSearch(
          new RomaniaRoadProblem(In(from), In(Bucharest)),
          (n: CostNode[RomaniaState, RomaniaAction]) => (2 - w) * n.cost + w * straightLine(n.state),
          NoAction
        )
        .map(_.cost)
    val cities = List(Arad, Lugoj, Oradea, Neamt, Eforie)
    cities.forall(c => pathAlgorithm(0.0, c) == Some(roadDistances(c)(Bucharest))) must beTrue
    cities.forall(c => pathAlgorithm(1.0, c) == romaniaAStar.searchNode(new RomaniaRoadProblem(In(c), In(Bucharest)), straightLine, NoAction).map(_.cost)) must beTrue
    // w = 2 is greedy best-first search: from Arad it goes through Fagaras, 32 km longer than the optimum
    pathAlgorithm(2.0, Arad) must beSome(roadDistances(Arad)(Bucharest) + 32)
  }

  import Exercises03Partial._

  // 3-Solving-Problems-By-Searching/ex_2
  "ch03_ex2: breadth-first search solves the rewriting puzzle by legal steps, and ABABAECCEC never reaches E" in {
    val problem = new Rewriting("ABBC")
    val plan    = bfs(problem)
    plan.map(_.size) must beSome(3)
    val states = plan.toList.flatMap(_.scanLeft(problem.initialState)(problem.result))
    states.lastOption must beSome("E")
    states.zip(states.drop(1)).forall { case (s, t) => problem.actions(s).exists(a => problem.result(s, a) == t) } must
      beTrue
    bfs(new Rewriting("ABABAECCEC")) must beNone
  }

  // 3-Solving-Problems-By-Searching/ex_3
  "ch03_ex3: the turning-point formulation of a maze finds an exit as near as the cell formulation, in fewer states" in {
    val maze = Vector("#########", "#.......#", "#.#####.#", "#.#...#.#", "#.#.#.#..", "#...#...#", "#########")
    val (start, exit) = ((3, 3), (8, 4))
    val cells         = new MazeCells(maze, start, exit)
    val points        = cells.free.filter(c => cells.isTurningPoint(c))
    val full          = ucs(cells, "").map(_.cost)
    val reduced       = ucs(new TurningPoints(cells), start).map(_.cost)
    full must beSome(8)
    reduced must beEqualTo(full)
    points.size must beLessThan(cells.free.size)
  }

  // 3-Solving-Problems-By-Searching/ex_4
  "ch03_ex4: coloring the nine sub-squares one at a time gives exactly the two checkerboards" in {
    def neighbors(i: Int): List[Int] =
      List(i - 3, i + 3, if (i % 3 > 0) i - 1 else -1, if (i % 3 < 2) i + 1 else -1).filter(j => j >= 0 && j < 9)
    def isGoal(s: String): Boolean = s.length == 9 && s.indices.forall(i => neighbors(i).forall(j => s.charAt(j) != s.charAt(i)))
    def expand(s: String): List[String] = if (s.length < 9) List(s + "R", s + "B") else Nil
    @scala.annotation.tailrec
    def enumerate(frontier: List[String], states: Int, solutions: List[String]): (Int, List[String]) = frontier match {
      case Nil       => (states, solutions)
      case s :: rest => enumerate(expand(s) ++ rest, states + 1, if (isGoal(s)) s :: solutions else solutions)
    }
    val (states, solutions) = enumerate(List(""), 0, Nil)
    states must beEqualTo(1023)
    solutions.sorted must beEqualTo(List("BRBRBRBRB", "RBRBRBRBR"))
  }

  // 3-Solving-Problems-By-Searching/ex_5
  "ch03_ex5: two friends meet by A* with half the straight-line distance, while twice it can overestimate" in {
    def d(i: City, j: City): Double = {
      val ((x1, y1), (x2, y2)) = (locations(i), locations(j))
      math.hypot((x1 - x2).toDouble, (y1 - y2).toDouble)
    }
    roadsFromCity.values.flatten.forall(road => d(road.from, road.to) <= road.cost) must beTrue
    List((Arad, Bucharest), (Oradea, Eforie), (Timisoara, Neamt)).forall {
      case (i, j) =>
        val problem = new Meeting(i, j)
        aStar(problem, (s: (City, City)) => d(s._1, s._2) / 2, (i, j)).map(_.cost) ==
          ucs(problem, (i, j)).map(_.cost)
    } must beTrue
    List((Arad, Oradea), (Arad, Zerind), (Pitesti, Bucharest), (Sibiu, RimnicuVilcea), (Urziceni, Hirsova)).exists {
      case (i, j) => ucs(new Meeting(i, j), (i, j)).exists(n => 2 * d(i, j) > n.cost)
    } must beTrue
  }

  // 3-Solving-Problems-By-Searching/ex_9
  "ch03_ex9: A* on the visibility graph of convex polygons finds the uniform-cost shortest path" in {
    val problem = new Visibility(
      List(Vector((2, 1), (5, 1), (5, 4), (2, 4)), Vector((6, 3), (9, 2), (8, 6)), Vector((3, 6), (6, 7), (4, 9))),
      (0, 0),
      (10, 8)
    )
    problem.inside((3.0, 2.0), problem.polygons.head) must beTrue
    val astar = aStar(problem, (v: (Int, Int)) => math.floor(1000 * problem.distance(v, problem.goal)), problem.goal)
    astar.map(_.cost) must beEqualTo(ucs(problem, problem.goal).map(_.cost))
    astar.exists(_.cost > 1000 * problem.distance((0, 0), problem.goal)) must beTrue
    val path = astar.toList.flatMap(n => nodePath(n).map(_.state))
    path.zip(path.drop(1)).forall { case (v, w) => problem.visible(v, w) } must beTrue
  }

  // 3-Solving-Problems-By-Searching/ex_20
  "ch03_ex20: iterative deepening with an in-place RESULT and its undo finds solutions as short as with copies" in {
    val random = new Random(20L)
    List.fill(4)(randomWalk(random, 8)).forall { state =>
      val copies = intIDSPuzzle.search(new EightPuzzleProblem(state), NoMove) match {
        case Success(DLSSolution(actions)) => Some(actions.size)
        case _                             => None
      }
      copies.contains(inPlaceIterativeDeepening(state))
    } must beTrue
  }

  // 3-Solving-Problems-By-Searching/ex_21
  "ch03_ex21: iterative lengthening search finds the uniform-cost optimum on 8-puzzles and on a TSP" in {
    val random = new Random(21L)
    List.fill(3)(randomWalk(random, 6)).forall { state =>
      val problem = new EightPuzzleProblem(state)
      iterativeLengthening(problem).map(_._1) == ucs(problem, NoMove).map(_.cost)
    } must beTrue
    val points    = Vector((0, 0), (4, 0), (4, 3), (1, 5), (2, 2))
    val distances = points.map(p => points.map(q => math.round(10 * math.hypot((p._1 - q._1).toDouble, (p._2 - q._2).toDouble)).toInt))
    val tsp       = new TravelingSalesmanProblem(distances)
    iterativeLengthening(tsp).map(_._1) must beEqualTo(ucs(tsp, -1).map(_.cost))
  }

  // 3-Solving-Problems-By-Searching/ex_24
  "ch03_ex24: in the 3x3 vacuum world uniform-cost search and A* clean the top row in 7 steps" in {
    val problem = new VacuumGrid((1, 1, Set((0, 0), (1, 0), (2, 0))))
    val h       = (s: ((Int, Int, Set[(Int, Int)]))) => s._3.size.toDouble
    val astar   = aStar(problem, h, "")
    ucs(problem, "").map(_.cost) must beSome(7)
    astar.map(_.cost) must beSome(7)
    val plan = astar.toList.flatMap(n => nodePath(n).drop(1).map(_.action))
    plan.foldLeft(problem.initialState)(problem.result)._3 must beEmpty
  }

  // 3-Solving-Problems-By-Searching/ex_33
  "ch03_ex33: A* with the largest half single-vehicle distance finds as few steps as breadth-first search" in {
    def manhattan(problem: Vehicles, s: List[(Int, Int)]): List[Int] =
      s.zip(problem.goal).map { case (p, g) => math.abs(p._1 - g._1) + math.abs(p._2 - g._2) }
    // a hop covers two squares, so a vehicle alone needs at least half its distance, rounded up
    List(2, 3).forall { n =>
      val problem = new Vehicles(n)
      val h       = (s: List[(Int, Int)]) => manhattan(problem, s).map(d => (d + 1) / 2).max.toDouble
      aStar(problem, h, Nil).map(_.cost) == bfs(problem).map(_.size)
    } must beTrue
    // the plain Manhattan distance overestimates the cost of some state: the costs of all the states, backwards from
    // the goal
    val problem = new Vehicles(3)
    val cells   = for { x <- (0 until 3).toList; y <- (0 until 3).toList } yield (x, y)
    val states  = for { a <- cells; b <- cells; c <- cells if Set(a, b, c).size == 3 } yield List(a, b, c)
    val predecessors = states.flatMap(s => problem.actions(s).map(next => next -> s)).groupMap(_._1)(_._2)
    @scala.annotation.tailrec
    def costs(frontier: List[List[(Int, Int)]], known: Map[List[(Int, Int)], Int]): Map[List[(Int, Int)], Int] =
      frontier match {
        case Nil => known
        case s :: rest =>
          val next = predecessors.getOrElse(s, Nil).filterNot(known.contains).distinct
          costs(rest ++ next, known ++ next.map(_ -> (known(s) + 1)))
      }
    val cost = costs(List(problem.goal), Map(problem.goal -> 0))
    states.exists(s => cost.get(s).exists(c => manhattan(problem, s).max > c)) must beTrue
  }

  // 3-Solving-Problems-By-Searching/ex_34
  "ch03_ex34: A* with the largest single-knight distance finds as few moves as breadth-first search" in {
    List((((0, 0), (4, 4)), ((4, 4), (0, 0))), (((0, 0), (1, 0)), ((2, 2), (3, 3)))).forall {
      case (start, goal) =>
        val problem = new Knights(start, goal)
        val h = (s: ((Int, Int), (Int, Int))) =>
          math.max(knightDistance(s._1, goal._1), knightDistance(s._2, goal._2)).toDouble
        aStar(problem, h, start).map(_.cost) == bfs(problem).map(_.size)
    } must beTrue
  }

  // 3-Solving-Problems-By-Searching/ex_38
  "ch03_ex38: A* with the MST heuristic finds the optimal tour, and the MST covers the way back" in {
    val random = new Random(38L)
    List.fill(3) {
      val points    = Vector.fill(6)((random.nextInt(1000), random.nextInt(1000)))
      val distances = points.map(p => points.map(q => math.round(math.hypot((p._1 - q._1).toDouble, (p._2 - q._2).toDouble)).toInt))
      val tsp       = new TravelingSalesmanProblem(distances)
      val best      = (1 to 5).toList.permutations.map(p => tsp.tourLength(0 :: p ::: List(0))).min
      def check(state: List[Int], depth: Int): Boolean =
        tsp.mstHeuristic(state) >= (if (tsp.isGoalState(state)) 0 else distances(state.last)(0) - 3) &&
          (depth >= 3 || tsp.actions(state).forall(a => check(tsp.result(state, a), depth + 1)))
      aStar(tsp, (s: List[Int]) => tsp.mstHeuristic(s), -1).map(_.cost).contains(best) && check(tsp.initialState, 0)
    }.forall(b => b) must beTrue
  }

  // 3-Solving-Problems-By-Searching/ex_39
  "ch03_ex39: Gaschnig's heuristic lies between the misplaced tiles and the true cost" in {
    gaschnig(EightPuzzle.goal) must beEqualTo(0)
    val random = new Random(39L)
    List.fill(8)(randomWalk(random, 20)).forall { s =>
      val cost = distancesFromGoal(s)
      EightPuzzle.misplacedTiles(EightPuzzle.goal)(s) <= gaschnig(s) && gaschnig(s) <= cost
    } must beTrue
  }

  // 3-Solving-Problems-By-Searching/ex_40
  "ch03_ex40: every admissible 8-puzzle heuristic is optimal, and the better informed expand fewer nodes" in {
    val heuristics: List[Vector[Int] => Double] = List(
      EightPuzzle.misplacedTiles(EightPuzzle.goal),
      s => gaschnig(s).toDouble,
      manhattanDistance(EightPuzzle.goal),
      s => linearConflict(s).toDouble
    )
    val random    = new Random(40L)
    val instances = List.fill(4)(randomWalk(random, 24))
    val results = instances.map { s =>
      heuristics.map { h =>
        val problem = new RecordingProblem(new EightPuzzleProblem(s))
        (aStar(problem, h, NoMove).map(_.cost), problem.expanded.size)
      }
    }
    results.forall(r => r.map(_._1).distinct.size == 1 && r.head._1.isDefined) must beTrue
    val List(misplaced, gaschnigCount, manhattan, conflict) = heuristics.indices.toList.map(k => results.map(_(k)._2).sum)
    conflict must beLessThanOrEqualTo(manhattan)
    manhattan must beLessThanOrEqualTo(misplaced)
    gaschnigCount must beLessThanOrEqualTo(misplaced)
  }
}

object Exercises03Spec {

  /** The binary state space of exercise 3.18: the successors of k are 2k and 2k + 1, up to 15. */
  final class BinaryTree(goal: Int) extends Problem[Int, String] {
    val expanded: mutable.ListBuffer[Int] = mutable.ListBuffer.empty[Int]
    def initialState: Int                = 1
    def isGoalState(state: Int): Boolean = state == goal
    def actions(state: Int): List[String] = {
      expanded += state
      if (2 * state + 1 <= 15) List("L", "R") else Nil
    }
    def result(state: Int, action: String): Int                 = if (action == "L") 2 * state else 2 * state + 1
    def stepCost(state: Int, action: String, childPrime: Int): Int = 1
  }

  /** A problem that records the states whose actions are asked, i.e., the expanded states. */
  final class RecordingProblem[S, A](problem: Problem[S, A]) extends Problem[S, A] {
    val expanded: mutable.ListBuffer[S] = mutable.ListBuffer.empty[S]
    def initialState: S                 = problem.initialState
    def isGoalState(state: S): Boolean  = problem.isGoalState(state)
    def actions(state: S): List[A] = {
      expanded += state
      problem.actions(state)
    }
    def result(state: S, action: A): S                       = problem.result(state, action)
    def stepCost(state: S, action: A, childPrime: S): Int = problem.stepCost(state, action, childPrime)
  }

  /** A graph given by its weighted edges; an action names the next node. */
  final class GraphProblem(start: String, goal: String, edges: Map[String, List[(String, Int)]])
      extends Problem[String, String] {
    def initialState: String                     = start
    def isGoalState(state: String): Boolean      = state == goal
    def actions(state: String): List[String]     = edges.getOrElse(state, Nil).map(_._1)
    def result(state: String, action: String): String = action
    def stepCost(state: String, action: String, childPrime: String): Int =
      edges.getOrElse(state, Nil).collectFirst { case (next, c) if next == childPrime => c }.getOrElse(Int.MaxValue)
  }

  val smallGraph: Map[String, List[(String, Int)]] =
    Map("S" -> List("A" -> 2, "B" -> 4), "A" -> List("B" -> 1), "B" -> List("G" -> 4), "G" -> Nil)

  /** A* that never reopens a closed state, as the GRAPH-SEARCH of the 3rd edition. */
  def aStarWithClosedSet(
      edges: Map[String, List[(String, Int)]],
      h: String => Double,
      start: String,
      goal: String
  ): Option[Int] = {
    @scala.annotation.tailrec
    def loop(frontier: List[(Double, Int, String)], closed: Set[String]): Option[Int] =
      if (frontier.isEmpty) None
      else {
        val best @ (_, g, state) = frontier.minBy(_._1)
        val rest                 = frontier.diff(List(best))
        if (state == goal) Some(g)
        else if (closed.contains(state)) loop(rest, closed)
        else {
          val children = edges.getOrElse(state, Nil).collect {
            case (next, c) if !closed.contains(next) => (g + c + h(next), g + c, next)
          }
          loop(rest ++ children, closed + state)
        }
      }
    loop(List((h(start), 0, start)), Set.empty)
  }

  def pathCost[S, A](problem: Problem[S, A], actions: List[A]): Int =
    actions
      .foldLeft((problem.initialState, 0)) {
        case ((state, cost), action) =>
          val next = problem.result(state, action)
          (next, cost + problem.stepCost(state, action, next))
      }
      ._2

  def city(state: RomaniaState): City = state match {
    case In(c) => c
  }

  val straightLine: RomaniaState => Double = state => straightLineDistanceToBucharest(city(state))

  /** The road distances between every two cities, by Dijkstra's algorithm. */
  lazy val roadDistances: Map[City, Map[City, Int]] = roadsFromCity.keys.map { source =>
    @scala.annotation.tailrec
    def loop(settled: Map[City, Int], tentative: Map[City, Int]): Map[City, Int] =
      if (tentative.isEmpty) settled
      else {
        val (c, d) = tentative.minBy(_._2)
        val updated = roadsFromCity(c).foldLeft(tentative - c) { (acc, road) =>
          if (settled.contains(road.to) || road.to == c) acc
          else acc.updated(road.to, math.min(acc.getOrElse(road.to, Int.MaxValue), d + road.cost))
        }
        loop(settled.updated(c, d), updated)
      }
    source -> loop(Map.empty, Map(source -> 0))
  }.toMap

  /** The coordinates of the cities on the map, as aima-python's romania_map.locations. */
  val locations: Map[City, (Int, Int)] = Map(
    Arad -> ((91, 492)), Bucharest -> ((400, 327)), Craiova -> ((253, 288)), Drobeta -> ((165, 299)),
    Eforie -> ((562, 293)), Fagaras -> ((305, 449)), Giurgiu -> ((375, 270)), Hirsova -> ((534, 350)),
    Iasi -> ((473, 506)), Lugoj -> ((165, 379)), Mehadia -> ((168, 339)), Neamt -> ((406, 537)),
    Oradea -> ((131, 571)), Pitesti -> ((320, 368)), RimnicuVilcea -> ((233, 410)), Sibiu -> ((207, 457)),
    Timisoara -> ((94, 410)), Urziceni -> ((456, 350)), Vaslui -> ((509, 444)), Zerind -> ((108, 531))
  )

  /** The distance of every reachable state of the 8-puzzle from the goal, by breadth-first search. */
  lazy val distancesFromGoal: Map[Vector[Int], Int] = {
    val problem  = new EightPuzzleProblem(EightPuzzle.goal)
    val distance = mutable.HashMap(EightPuzzle.goal -> 0)
    val queue    = mutable.Queue(EightPuzzle.goal)
    while (queue.nonEmpty) {
      val state = queue.dequeue()
      problem.actions(state).foreach { action =>
        val next = problem.result(state, action)
        if (!distance.contains(next)) {
          distance(next) = distance(state) + 1
          queue.enqueue(next)
          ()
        }
      }
    }
    distance.toMap
  }

  /** A state reached from the goal by the given number of random moves. */
  def randomWalk(random: Random, moves: Int): Vector[Int] = {
    val problem = new EightPuzzleProblem(EightPuzzle.goal)
    (1 to moves).foldLeft(EightPuzzle.goal) { (state, _) =>
      val actions = problem.actions(state)
      problem.result(state, actions(random.nextInt(actions.size)))
    }
  }

  val intTag: ClassTag[Int]                                   = classTag[Int]
  val stringTag: ClassTag[String]                             = classTag[String]
  val intNodeTag: ClassTag[StateNode[Int, String]]            = classTag[StateNode[Int, String]]
  val stringCostTag: ClassTag[CostNode[String, String]]       = classTag[CostNode[String, String]]
  val gridCostTag: ClassTag[CostNode[(Int, Int), String]]     = classTag[CostNode[(Int, Int), String]]
  val gridNodeTag: ClassTag[StateNode[(Int, Int), String]]    = classTag[StateNode[(Int, Int), String]]
  val gridTag: ClassTag[(Int, Int)]                           = classTag[(Int, Int)]
  val puzzleCostTag: ClassTag[CostNode[Vector[Int], Move]]    = classTag[CostNode[Vector[Int], Move]]
  val puzzleTag: ClassTag[Vector[Int]]                        = classTag[Vector[Int]]
  val moveTag: ClassTag[Move]                                 = classTag[Move]
  val puzzleHNodeTag: ClassTag[HeuristicsNode[Vector[Int], Move]] = classTag[HeuristicsNode[Vector[Int], Move]]

  /** A chain 0, 1, ..., n of states, with the goal at the far end. */
  final class Chain(n: Int) extends Problem[Int, String] {
    def initialState: Int                                         = 0
    def isGoalState(state: Int): Boolean                          = state == n
    def actions(state: Int): List[String]                         = if (state < n) List("next") else Nil
    def result(state: Int, action: String): Int                   = state + 1
    def stepCost(state: Int, action: String, childPrime: Int): Int = 1
  }

  /** Missionaries and cannibals: the people and the boat on the starting bank; an action carries (m, c) people. */
  final class MissionariesAndCannibals extends Problem[(Int, Int, Int), (Int, Int)] {
    def initialState: (Int, Int, Int)                = (3, 3, 1)
    def isGoalState(state: (Int, Int, Int)): Boolean = state == ((0, 0, 0))
    def safe(state: (Int, Int, Int)): Boolean = {
      val (m, c, _) = state
      m >= 0 && m <= 3 && c >= 0 && c <= 3 && (m == 0 || m >= c) && (m == 3 || 3 - m >= 3 - c)
    }
    def actions(state: (Int, Int, Int)): List[(Int, Int)] =
      List((1, 0), (2, 0), (0, 1), (0, 2), (1, 1)).filter(load => safe(result(state, load)))
    def result(state: (Int, Int, Int), action: (Int, Int)): (Int, Int, Int) = {
      val (m, c, boat) = state
      val sign         = if (boat == 1) -1 else 1
      (m + sign * action._1, c + sign * action._2, 1 - boat)
    }
    def stepCost(state: (Int, Int, Int), action: (Int, Int), childPrime: (Int, Int, Int)): Int = 1
  }

  val jugsNodeTag: ClassTag[StateNode[Vector[Int], PourAction]] = classTag[StateNode[Vector[Int], PourAction]]
  val pourTag: ClassTag[PourAction]                             = classTag[PourAction]
  val bankTag: ClassTag[(Int, Int, Int)]                        = classTag[(Int, Int, Int)]
  val loadTag: ClassTag[(Int, Int)]                             = classTag[(Int, Int)]
  val bankNodeTag: ClassTag[StateNode[(Int, Int, Int), (Int, Int)]] = classTag[StateNode[(Int, Int, Int), (Int, Int)]]
  val bankCostTag: ClassTag[CostNode[(Int, Int, Int), (Int, Int)]]  = classTag[CostNode[(Int, Int, Int), (Int, Int)]]

  object jugsBFS extends BreadthFirstSearch[Vector[Int], PourAction] {
    implicit val sCT: ClassTag[Vector[Int]]                       = puzzleTag
    implicit val aCT: ClassTag[PourAction]                        = pourTag
    implicit val nCT: ClassTag[StateNode[Vector[Int], PourAction]] = jugsNodeTag
  }
  object crossingBFS extends BreadthFirstSearch[(Int, Int, Int), (Int, Int)] {
    implicit val sCT: ClassTag[(Int, Int, Int)]                         = bankTag
    implicit val aCT: ClassTag[(Int, Int)]                              = loadTag
    implicit val nCT: ClassTag[StateNode[(Int, Int, Int), (Int, Int)]] = bankNodeTag
  }
  object crossingUCS extends UniformCostSearch[(Int, Int, Int), (Int, Int)] {
    implicit val nCT: ClassTag[CostNode[(Int, Int, Int), (Int, Int)]] = bankCostTag
  }
  object intDFS extends DepthFirstGraphSearch[Int, String] {
    implicit val sCT: ClassTag[Int]                    = intTag
    implicit val aCT: ClassTag[String]                 = stringTag
    implicit val nCT: ClassTag[StateNode[Int, String]] = intNodeTag
  }

  object intBFS extends BreadthFirstSearch[Int, String] {
    implicit val sCT: ClassTag[Int]                    = intTag
    implicit val aCT: ClassTag[String]                 = stringTag
    implicit val nCT: ClassTag[StateNode[Int, String]] = intNodeTag
  }
  object intDLS extends DepthLimitedTreeSearch[Int, String] {
    implicit val nCT: ClassTag[StateNode[Int, String]] = intNodeTag
  }
  object intIDS extends IterativeDeepeningSearch[Int, String] {
    val depthLimitedTreeSearch: DepthLimitedTreeSearch[Int, String] = intDLS
  }
  object gridBFS extends BreadthFirstSearch[(Int, Int), String] {
    implicit val sCT: ClassTag[(Int, Int)]                    = gridTag
    implicit val aCT: ClassTag[String]                        = stringTag
    implicit val nCT: ClassTag[StateNode[(Int, Int), String]] = gridNodeTag
  }
  object gridAStar extends AStarSearch[(Int, Int), String] {
    implicit val nCT: ClassTag[CostNode[(Int, Int), String]] = gridCostTag
  }
  object stringAStar extends AStarSearch[String, String] {
    implicit val nCT: ClassTag[CostNode[String, String]] = stringCostTag
  }
  object stringUCS extends UniformCostSearch[String, String] {
    implicit val nCT: ClassTag[CostNode[String, String]] = stringCostTag
  }
  object romaniaAStar extends AStarSearch[RomaniaState, RomaniaAction] {
    implicit val nCT: ClassTag[CostNode[RomaniaState, RomaniaAction]] = cnCTag
  }
  object romaniaGreedy extends GreedyBestFirstSearch[RomaniaState, RomaniaAction] {
    implicit val nCT: ClassTag[CostNode[RomaniaState, RomaniaAction]] = cnCTag
  }
  object romaniaUCS extends UniformCostSearch[RomaniaState, RomaniaAction] {
    implicit val nCT: ClassTag[CostNode[RomaniaState, RomaniaAction]] = cnCTag
  }
  object puzzleAStar extends AStarSearch[Vector[Int], Move] {
    implicit val nCT: ClassTag[CostNode[Vector[Int], Move]] = puzzleCostTag
  }
  object puzzleRBFS extends RecursiveBestFirstSearch[Vector[Int], Move] {
    implicit val nCT: ClassTag[HeuristicsNode[Vector[Int], Move]] = puzzleHNodeTag
    implicit val sCT: ClassTag[Vector[Int]]                       = puzzleTag
    implicit val aCT: ClassTag[Move]                              = moveTag
  }
}

/** The problems and the searches of the exercises of chapter 3 that the library does not have. */
object Exercises03Partial {

  /** A* graph search of the library, as a function. */
  def aStar[S, A](problem: Problem[S, A], h: S => Double, noAction: A): Option[CostNode[S, A]] = {
    val tag: ClassTag[CostNode[S, A]] = classTag[CostNode[S, A]]
    val search = new AStarSearch[S, A] {
      implicit val nCT: ClassTag[CostNode[S, A]] = tag
    }
    search.searchNode(problem, h, noAction)
  }

  /** Uniform-cost search, i.e., A* with h = 0. */
  def ucs[S, A](problem: Problem[S, A], noAction: A): Option[CostNode[S, A]] = aStar(problem, (_: S) => 0.0, noAction)

  /** The nodes of the path to the node, from the root. */
  def nodePath[S, A](node: CostNode[S, A]): List[CostNode[S, A]] = {
    @scala.annotation.tailrec
    def loop(n: CostNode[S, A], acc: List[CostNode[S, A]]): List[CostNode[S, A]] = n.parent match {
      case None    => n :: acc
      case Some(p) => loop(p, n :: acc)
    }
    loop(node, Nil)
  }

  /** Breadth-first graph search with the goal test on generation: the actions of a shortest solution. */
  def bfs[S, A](problem: Problem[S, A]): Option[List[A]] = {
    val seen                   = mutable.HashSet(problem.initialState)
    val queue                  = mutable.Queue((problem.initialState, List.empty[A]))
    var found: Option[List[A]] = if (problem.isGoalState(problem.initialState)) Some(Nil) else None
    while (found.isEmpty && queue.nonEmpty) {
      val (state, path) = queue.dequeue()
      problem.actions(state).foreach { action =>
        val next = problem.result(state, action)
        if (found.isEmpty && !seen.contains(next)) {
          seen += next
          if (problem.isGoalState(next)) found = Some((action :: path).reverse)
          else {
            queue.enqueue((next, action :: path))
            ()
          }
        }
      }
    }
    found
  }

  /** The rewriting puzzle: AC = E, AB = BC, BB = E and Ex = x, used so that a sequence never grows. */
  final class Rewriting(val initialState: String) extends Problem[String, (Int, String, String)] {
    private val rules = List(("AC", "E"), ("AB", "BC"), ("BB", "E"), ("BC", "AB"))
    def isGoalState(state: String): Boolean = state == "E"
    def actions(state: String): List[(Int, String, String)] = {
      val rewrites = rules.flatMap {
        case (from, to) => state.indices.filter(i => state.startsWith(from, i)).map(i => (i, from, to))
      }
      val erasures = (0 until state.length - 1).filter(i => state(i) == 'E').map(i => (i, "E" + state(i + 1), state(i + 1).toString))
      rewrites ++ erasures
    }
    def result(state: String, action: (Int, String, String)): String =
      state.substring(0, action._1) + action._3 + state.substring(action._1 + action._2.length)
    def stepCost(state: String, action: (Int, String, String), childPrime: String): Int = 1
  }

  private val compass: List[(String, (Int, Int))] = List("N" -> ((0, -1)), "E" -> ((1, 0)), "S" -> ((0, 1)), "W" -> ((-1, 0)))

  /** A maze of free cells '.', moving one cell at a time. */
  final class MazeCells(maze: Vector[String], val initialState: (Int, Int), val exit: (Int, Int))
      extends Problem[(Int, Int), String] {
    def open(c: (Int, Int)): Boolean =
      c._2 >= 0 && c._2 < maze.size && c._1 >= 0 && c._1 < maze(c._2).length && maze(c._2)(c._1) == '.'
    val free: List[(Int, Int)] = for { y <- maze.indices.toList; x <- maze(y).indices.toList if open((x, y)) } yield (x, y)
    def isGoalState(state: (Int, Int)): Boolean = state == exit
    def actions(state: (Int, Int)): List[String] =
      compass.collect { case (d, (dx, dy)) if open((state._1 + dx, state._2 + dy)) => d }
    def result(state: (Int, Int), action: String): (Int, Int) = {
      val (dx, dy) = compass.toMap.apply(action)
      (state._1 + dx, state._2 + dy)
    }
    def stepCost(state: (Int, Int), action: String, childPrime: (Int, Int)): Int = 1
    /** A cell where one can turn, i.e., not the middle of a straight corridor, or the start or the exit. */
    def isTurningPoint(c: (Int, Int)): Boolean = {
      val ds = actions(c)
      c == initialState || c == exit || !(ds == List("N", "S") || ds == List("E", "W"))
    }
  }

  /** The maze with the turning points only, joined by the corridors between them. */
  final class TurningPoints(cells: MazeCells) extends Problem[(Int, Int), (Int, Int)] {
    private def corridors(p: (Int, Int)): List[((Int, Int), Int)] = compass.collect {
      case (_, (dx, dy)) if cells.open((p._1 + dx, p._2 + dy)) =>
        Iterator.iterate(((p._1 + dx, p._2 + dy), 1)) { case ((x, y), d) => ((x + dx, y + dy), d + 1) }
          .find { case (c, _) => cells.isTurningPoint(c) }
          .get
    }
    def initialState: (Int, Int)                              = cells.initialState
    def isGoalState(state: (Int, Int)): Boolean               = cells.isGoalState(state)
    def actions(state: (Int, Int)): List[(Int, Int)]          = corridors(state).map(_._1)
    def result(state: (Int, Int), action: (Int, Int)): (Int, Int) = action
    def stepCost(state: (Int, Int), action: (Int, Int), childPrime: (Int, Int)): Int =
      corridors(state).collectFirst { case (c, d) if c == childPrime => d }.getOrElse(Int.MaxValue)
  }

  /** Two friends on the map of Romania move at the same time to neighboring cities, until they meet; a step costs
    * the longer of the two roads.
    */
  final class Meeting(i: City, j: City) extends Problem[(City, City), (City, City)] {
    private def road(a: City, b: City): Int = roadsFromCity(a).find(_.to == b).map(_.cost).getOrElse(Int.MaxValue)
    def initialState: (City, City)                = (i, j)
    def isGoalState(state: (City, City)): Boolean = state._1 == state._2
    def actions(state: (City, City)): List[(City, City)] =
      for { a <- roadsFromCity(state._1).map(_.to); b <- roadsFromCity(state._2).map(_.to) } yield (a, b)
    def result(state: (City, City), action: (City, City)): (City, City) = action
    def stepCost(state: (City, City), action: (City, City), childPrime: (City, City)): Int =
      math.max(road(state._1, childPrime._1), road(state._2, childPrime._2))
  }

  /** The vertices of convex polygons (counterclockwise), the start and the goal; one moves straight between two
    * vertices that see each other, at a cost of 1000 times the distance, rounded up.
    */
  final class Visibility(val polygons: List[Vector[(Int, Int)]], val initialState: (Int, Int), val goal: (Int, Int))
      extends Problem[(Int, Int), (Int, Int)] {
    private def cross(o: (Double, Double), a: (Double, Double), b: (Double, Double)): Double =
      (a._1 - o._1) * (b._2 - o._2) - (a._2 - o._2) * (b._1 - o._1)
    private def d(p: (Int, Int)): (Double, Double) = (p._1.toDouble, p._2.toDouble)
    private def properCross(p: (Int, Int), q: (Int, Int), r: (Int, Int), s: (Int, Int)): Boolean =
      cross(d(p), d(q), d(r)) * cross(d(p), d(q), d(s)) < 0 && cross(d(r), d(s), d(p)) * cross(d(r), d(s), d(q)) < 0
    def inside(point: (Double, Double), polygon: Vector[(Int, Int)]): Boolean =
      polygon.indices.forall(i => cross(d(polygon(i)), d(polygon((i + 1) % polygon.size)), point) > 0)
    def distance(a: (Int, Int), b: (Int, Int)): Double = math.hypot((a._1 - b._1).toDouble, (a._2 - b._2).toDouble)
    def visible(a: (Int, Int), b: (Int, Int)): Boolean = {
      val middle = ((a._1 + b._1) / 2.0, (a._2 + b._2) / 2.0)
      polygons.forall { polygon =>
        !inside(middle, polygon) &&
        polygon.indices.forall(i => !properCross(a, b, polygon(i), polygon((i + 1) % polygon.size)))
      }
    }
    val vertices: List[(Int, Int)]                                = initialState :: goal :: polygons.flatten
    def isGoalState(state: (Int, Int)): Boolean                   = state == goal
    def actions(state: (Int, Int)): List[(Int, Int)]              = vertices.filter(w => w != state && visible(state, w))
    def result(state: (Int, Int), action: (Int, Int)): (Int, Int) = action
    def stepCost(state: (Int, Int), action: (Int, Int), childPrime: (Int, Int)): Int =
      math.ceil(1000 * distance(state, childPrime)).toInt
  }

  val tagPuzzleNode: ClassTag[StateNode[Vector[Int], Move]] = classTag[StateNode[Vector[Int], Move]]

  object puzzleDLS extends DepthLimitedTreeSearch[Vector[Int], Move] {
    implicit val nCT: ClassTag[StateNode[Vector[Int], Move]] = tagPuzzleNode
  }
  object intIDSPuzzle extends IterativeDeepeningSearch[Vector[Int], Move] {
    val depthLimitedTreeSearch: DepthLimitedTreeSearch[Vector[Int], Move] = puzzleDLS
  }

  /** Iterative deepening on one array of the 8-puzzle, moving the blank and moving it back: the solution length. */
  def inPlaceIterativeDeepening(state: Vector[Int]): Int = {
    val s     = state.toArray
    val moves = List(-3, 3, -1, 1)
    def legal(b: Int, m: Int): Boolean =
      (m == -3 && b >= 3) || (m == 3 && b < 6) || (m == -1 && b % 3 != 0) || (m == 1 && b % 3 != 2)
    def swap(i: Int, j: Int): Unit = {
      val t = s(i)
      s(i) = s(j)
      s(j) = t
    }
    def dls(limit: Int): Int =
      if (s.toVector == EightPuzzle.goal) 0
      else if (limit == 0) -1
      else {
        val b = s.indexOf(0)
        moves.iterator.filter(legal(b, _)).map { m =>
          swap(b, b + m)
          val r = dls(limit - 1)
          swap(b, b + m)
          r
        }.find(_ >= 0).map(_ + 1).getOrElse(-1)
      }
    Iterator.from(0).map(dls).find(_ >= 0).get
  }

  /** Iterative lengthening: depth-first search bounded by the path cost, the bound raised each time to the lowest
    * cost that exceeded it; the cost and the actions of the first solution.
    */
  def iterativeLengthening[S, A](problem: Problem[S, A]): Option[(Int, List[A])] = {
    def search(bound: Int): (Option[(Int, List[A])], Int) = {
      var next = Int.MaxValue
      def dfs(state: S, cost: Int, path: List[A]): Option[(Int, List[A])] =
        if (cost > bound) {
          next = math.min(next, cost)
          None
        } else if (problem.isGoalState(state)) Some((cost, path.reverse))
        else
          problem.actions(state).iterator.map { a =>
            val child = problem.result(state, a)
            dfs(child, cost + problem.stepCost(state, a, child), a :: path)
          }.collectFirst { case Some(r) => r }
      val found = dfs(problem.initialState, 0, Nil)
      (found, next)
    }
    @scala.annotation.tailrec
    def loop(bound: Int): Option[(Int, List[A])] = search(bound) match {
      case (Some(r), _)          => Some(r)
      case (None, Int.MaxValue)  => None
      case (None, next)          => loop(next)
    }
    loop(0)
  }

  /** The 3x3 vacuum world: the location of the agent and the dirty squares; y = 0 is the top row. */
  final class VacuumGrid(val initialState: (Int, Int, Set[(Int, Int)])) extends Problem[(Int, Int, Set[(Int, Int)]), String] {
    private val moves = List("Left" -> ((-1, 0)), "Right" -> ((1, 0)), "Up" -> ((0, -1)), "Down" -> ((0, 1)))
    def isGoalState(state: (Int, Int, Set[(Int, Int)])): Boolean = state._3.isEmpty
    def actions(state: (Int, Int, Set[(Int, Int)])): List[String] = {
      val (x, y, dirt) = state
      val go = moves.collect { case (m, (dx, dy)) if x + dx >= 0 && x + dx < 3 && y + dy >= 0 && y + dy < 3 => m }
      if (dirt.contains((x, y))) "Suck" :: go else go
    }
    def result(state: (Int, Int, Set[(Int, Int)]), action: String): (Int, Int, Set[(Int, Int)]) = {
      val (x, y, dirt) = state
      if (action == "Suck") (x, y, dirt - ((x, y)))
      else moves.toMap.get(action).fold(state) { case (dx, dy) => (x + dx, y + dy, dirt) }
    }
    def stepCost(state: (Int, Int, Set[(Int, Int)]), action: String, childPrime: (Int, Int, Set[(Int, Int)])): Int = 1
  }

  private val steps = List((0, 0), (1, 0), (-1, 0), (0, 1), (0, -1))

  /** n vehicles on an n x n grid, vehicle i from (i, 0) to (n - 1 - i, n - 1): each stays or moves one square, or
    * hops over a vehicle next to it that stays; no two vehicles share a square or swap squares. An action is the
    * list of the next positions.
    */
  final class Vehicles(n: Int) extends Problem[List[(Int, Int)], List[(Int, Int)]] {
    val initialState: List[(Int, Int)] = (0 until n).toList.map(i => (i, 0))
    val goal: List[(Int, Int)]         = (0 until n).toList.map(i => (n - 1 - i, n - 1))
    private def inside(p: (Int, Int)): Boolean = p._1 >= 0 && p._1 < n && p._2 >= 0 && p._2 < n
    def isGoalState(state: List[(Int, Int)]): Boolean = state == goal
    def actions(state: List[(Int, Int)]): List[List[(Int, Int)]] = {
      // the options of each vehicle: the next position and the vehicle it hops over, if any
      val options = state.map {
        case (x, y) =>
          val plain = steps.map { case (dx, dy) => ((x + dx, y + dy), -1) }.filter(o => inside(o._1))
          val hops = steps.drop(1).flatMap {
            case (dx, dy) =>
              val j = state.indexOf((x + dx, y + dy))
              val land = (x + 2 * dx, y + 2 * dy)
              if (j >= 0 && inside(land)) List((land, j)) else Nil
          }
          plain ++ hops
      }
      val combinations = options.foldRight(List(List.empty[((Int, Int), Int)])) { (opts, rest) =>
        for { o <- opts; r <- rest } yield o :: r
      }
      combinations.filter { chosen =>
        val positions = chosen.map(_._1)
        val jumped    = chosen.map(_._2).filter(_ >= 0)
        positions.distinct.size == positions.size &&
        jumped.distinct.size == jumped.size &&
        jumped.forall(j => positions(j) == state(j)) &&
        state.indices.forall(a => state.indices.forall(b => a == b || !(positions(a) == state(b) && positions(b) == state(a))))
      }.map(_.map(_._1))
    }
    def result(state: List[(Int, Int)], action: List[(Int, Int)]): List[(Int, Int)] = action
    def stepCost(state: List[(Int, Int)], action: List[(Int, Int)], childPrime: List[(Int, Int)]): Int = 1
  }

  private val jumps = List((1, 2), (2, 1), (-1, 2), (-2, 1), (1, -2), (2, -1), (-1, -2), (-2, -1))
  private def onBoard(p: (Int, Int)): Boolean = p._1 >= 0 && p._1 < 5 && p._2 >= 0 && p._2 < 5

  /** One knight alone on the 5 x 5 board. */
  final class Knight(val initialState: (Int, Int), goal: (Int, Int)) extends Problem[(Int, Int), (Int, Int)] {
    def isGoalState(state: (Int, Int)): Boolean = state == goal
    def actions(state: (Int, Int)): List[(Int, Int)] =
      jumps.map { case (dx, dy) => (state._1 + dx, state._2 + dy) }.filter(onBoard)
    def result(state: (Int, Int), action: (Int, Int)): (Int, Int) = action
    def stepCost(state: (Int, Int), action: (Int, Int), childPrime: (Int, Int)): Int = 1
  }

  def knightDistance(from: (Int, Int), to: (Int, Int)): Int = bfs(new Knight(from, to)).map(_.size).getOrElse(Int.MaxValue)

  /** Two knights that move at the same time (one of them may stay) and never share a square. */
  final class Knights(val initialState: ((Int, Int), (Int, Int)), goal: ((Int, Int), (Int, Int)))
      extends Problem[((Int, Int), (Int, Int)), ((Int, Int), (Int, Int))] {
    def isGoalState(state: ((Int, Int), (Int, Int))): Boolean = state == goal
    def actions(state: ((Int, Int), (Int, Int))): List[((Int, Int), (Int, Int))] = {
      val (a, b) = state
      for {
        ja <- (0, 0) :: jumps
        jb <- (0, 0) :: jumps
        if ja != ((0, 0)) || jb != ((0, 0))
        na = (a._1 + ja._1, a._2 + ja._2)
        nb = (b._1 + jb._1, b._2 + jb._2)
        if onBoard(na) && onBoard(nb) && na != nb
      } yield (na, nb)
    }
    def result(state: ((Int, Int), (Int, Int)), action: ((Int, Int), (Int, Int))): ((Int, Int), (Int, Int)) = action
    def stepCost(state: ((Int, Int), (Int, Int)), action: ((Int, Int), (Int, Int)), childPrime: ((Int, Int), (Int, Int))): Int = 1
  }

  /** Gaschnig's heuristic: the moves needed when any tile may swap with the blank. */
  def gaschnig(state: Vector[Int]): Int = {
    val goal = EightPuzzle.goal
    @scala.annotation.tailrec
    def loop(s: Vector[Int], moves: Int): Int = {
      val b = s.indexOf(0)
      if (b == 8) {
        s.indices.find(i => s(i) != goal(i)) match {
          case None        => moves
          case Some(wrong) => loop(s.updated(b, s(wrong)).updated(wrong, 0), moves + 1)
        }
      } else {
        // the blank is on the square of tile b + 1, which moves there
        val i = s.indexOf(b + 1)
        loop(s.updated(b, b + 1).updated(i, 0), moves + 1)
      }
    }
    loop(state, 0)
  }

  /** The Manhattan distance plus two moves for each tile to take out of a row or a column to undo its conflicts. */
  def linearConflict(state: Vector[Int]): Int = {
    val goal = EightPuzzle.goal
    val extra = (for { line <- 0 until 3; row <- List(true, false) } yield {
      val squares = (0 until 3).map(k => if (row) line * 3 + k else k * 3 + line)
      val targets = squares.map(state).filter { t =>
        t != 0 && (if (row) goal.indexOf(t) / 3 == line else goal.indexOf(t) % 3 == line)
      }.map(t => if (row) goal.indexOf(t) % 3 else goal.indexOf(t) / 3)
      val conflicts =
        if (targets.size == 2) { if (targets(0) > targets(1)) 1 else 0 }
        else if (targets.size == 3) {
          val inversions = List((0, 1), (0, 2), (1, 2)).count { case (i, j) => targets(i) > targets(j) }
          if (inversions == 0) 0 else if (inversions == 3) 2 else 1
        } else 0
      2 * conflicts
    }).sum
    manhattanDistance(goal)(state).toInt + extra
  }
}
