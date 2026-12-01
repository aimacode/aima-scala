package aima.core.exercises

import aima.core.search.{CostNode, HeuristicsNode, Problem, StateNode}
import aima.core.search.informed.{
  AStarSearch,
  GreedyBestFirstSearch,
  RecursiveBestFirstSearch,
  Solution => RBFSSolution
}
import aima.core.search.problems.EightPuzzle.{EightPuzzleProblem, Move, NoMove, isSolvable, manhattanDistance}
import aima.core.search.problems.{EightPuzzle, GridProblem}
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
