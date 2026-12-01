package aima.core.exercises

import aima.core.agent.basic.{LRTAStarAgent, LRTAStarAgentState, OnlineDFSAgent, OnlineDFSAgentState}
import aima.core.environment.polygon.{
  ConvexPolygon,
  GoBack,
  Point,
  PolygonAgentState,
  PolygonNavigation,
  PolygonNavigationAgentProgram,
  PolygonWorld,
  PolygonWorldState,
  Recovery,
  RejoinRoute,
  Replan
}
import aima.core.fp.Eqv
import aima.core.search.Problem
import aima.core.search.api.OnlineSearchProblem
import aima.core.search.contingency.{AndOrGraphSearch, ConditionalPlanningFailure}
import aima.core.search.contingency.ErraticVacuumWorld
import aima.core.search.contingency.ErraticVacuumWorld.{Clean, VacuumState}
import aima.core.search.local.SimulatedAnnealingSearch.BasicSchedule
import aima.core.search.local.{HillClimbing, LocalBeamSearch, RandomRestartHillClimbing, SimulatedAnnealingSearch}
import aima.core.search.problems.PeakFindingProblem
import org.specs2.mutable.Specification

import scala.annotation.tailrec
import scala.collection.mutable
import scala.math.Ordering.Double.TotalOrdering
import scala.reflect.{ClassTag, classTag}
import scala.util.{Random, Success}

/**
 * Tests of the exercises of chapter 4 (Beyond Classical Search) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises04Spec extends Specification {
  import Exercises04Spec._

  // 4-Beyond-Classical-Search/ex_1
  "ch04_ex1: local beam search with k = 1 is hill climbing, and annealing at zero temperature never goes downhill" in {
    val random = new Random(1L)
    val grid   = List.fill(6)(List.fill(6)(random.nextInt(50)))
    val starts = for { x <- (0 until 6).toList; y <- (0 until 6).toList } yield (x, y)
    starts.forall { start =>
      val problem = PeakFindingProblem(start, grid)
      LocalBeamSearch(problem.value)(problem, k = 1) == HillClimbing(problem.value)(problem)
    } must beTrue
    val frozen = BasicSchedule.schedule(BasicSchedule.ScheduleParams(k = 0, lam = 0.045, limit = 200))
    starts.forall { start =>
      val problem = PeakFindingProblem(start, grid)
      SimulatedAnnealingSearch((s: (Int, Int)) => problem.value(s), problem, frozen) match {
        case Success(state) => problem.value(state) >= problem.value(start)
        case _              => false
      }
    } must beTrue
  }

  // 4-Beyond-Classical-Search/ex_4
  "ch04_ex4: hill climbing on 8 queens stops at a local maximum, and random restarts reach a solution" in {
    val random  = new Random(4L)
    val problem = new CompleteStateQueens(randomQueens(random))
    val local   = HillClimbing(problem.value)(problem)
    successors(problem, local).forall(s => problem.value(s) <= problem.value(local)) must beTrue
    val solved = RandomRestartHillClimbing(problem.value)(problem, randomQueens, new Random(44L), restarts = 200)
    attackingPairs(solved) must beEqualTo(0)
    // every state has 56 neighbours, as in the community answer
    successors(problem, problem.initialState).size must beEqualTo(56)
  }

  // 4-Beyond-Classical-Search/ex_3
  "ch04_ex3: hill climbing on random 6-city tours returns a tour at least as long as the optimum" in {
    val random = new Random(3L)
    List.fill(4) {
      val points    = Vector.fill(6)((random.nextInt(100), random.nextInt(100)))
      val distances = points.map(p => points.map(q => math.hypot((p._1 - q._1).toDouble, (p._2 - q._2).toDouble)))
      val problem   = new TourSwaps(distances, random.shuffle((0 until 6).toVector))
      val climbed   = HillClimbing(problem.value)(problem)
      val optimum   = (1 until 6).toVector.permutations.map(p => problem.length(0 +: p)).min
      climbed.sorted == (0 until 6).toVector && problem.length(climbed) >= optimum - 1e-9
    }.forall(identity) must beTrue
  }

  // 4-Beyond-Classical-Search/ex_10
  "ch04_ex10: the sensorless erratic vacuum world from all 8 states reaches no goal belief" in {
    val beliefs = reachableBeliefs(ErraticVacuumWorld.states.values.toSet)
    beliefs.size must beGreaterThan(1)
    beliefs.exists(_.forall(goal)) must beFalse
    // as in the community answer: only three belief states are reachable
    val all   = ErraticVacuumWorld.states.values.toSet
    val left  = Set(1, 3, 5, 7).map(ErraticVacuumWorld.states)
    val right = Set(2, 4, 6, 8).map(ErraticVacuumWorld.states)
    beliefs must beEqualTo(Set(all, left, right))
  }

  // 4-Beyond-Classical-Search/ex_11
  "ch04_ex11: the sensorless erratic vacuum world from the states 1, 3, 5 and 7 reaches no goal belief" in {
    val beliefs = reachableBeliefs(Set(1, 3, 5, 7).map(ErraticVacuumWorld.states))
    beliefs.size must beGreaterThan(1)
    beliefs.exists(_.forall(goal)) must beFalse
    // two belief states, as in the community answer
    beliefs must beEqualTo(Set(Set(1, 3, 5, 7).map(ErraticVacuumWorld.states), Set(2, 4, 6, 8).map(ErraticVacuumWorld.states)))
  }

  import Exercises04Partial._

  // 4-Beyond-Classical-Search/ex_5
  "ch04_ex5: AND-OR search with a table of solved states returns plans that work, as the original one does" in {
    ErraticVacuumWorld.states.values.forall { start =>
      val (plan, solved) = andOrWithTable(start)
      plan.exists(p => planWorks(start, p)) &&
      solved.forall { case (s, p) => planWorks(s, p) } &&
      erraticSearch.andOrGraphSearch(new ErraticVacuumWorld.ErraticVacuumProblem(start)) != ConditionalPlanningFailure
    } must beTrue
  }

  // 4-Beyond-Classical-Search/ex_6
  "ch04_ex6: the slippery vacuum world has no acyclic plan, but a cyclic one that ends clean with probability 1" in {
    val start = ("A", true, true)
    acyclicSlippery(start, Nil) must beFalse
    val (policy, distance) = cyclicPolicy
    distance.size must beEqualTo(8)
    // from every state the plan reaches, it has an action, until the goal
    @scala.annotation.tailrec
    def reach(frontier: List[Slippery], seen: Set[Slippery]): Set[Slippery] = frontier match {
      case Nil => seen
      case s :: rest =>
        val next = if (slipperyGoal(s)) Nil else slipperyResults(s, policy(s)).filterNot(seen.contains)
        reach(rest ++ next, seen ++ next)
    }
    reach(List(start), Set(start)).forall(s => slipperyGoal(s) || policy.contains(s)) must beTrue
    val random = new Random(6L)
    val steps = Iterator
      .iterate(start) { s =>
        val outcomes = slipperyResults(s, policy(s))
        outcomes(random.nextInt(outcomes.size))
      }
      .indexWhere(slipperyGoal)
    steps must beGreaterThanOrEqualTo(3)
    // [Suck, L: Right, if State = 5 then L else Suck], as in the community answer
    policy(start) must beEqualTo("Suck")
    (policy(("A", false, true)), policy(("B", false, true))) must beEqualTo(("Right", "Suck"))
  }

  // 4-Beyond-Classical-Search/ex_7
  "ch04_ex7: in the sensorless vacuum world h(b) = max h*(s) is admissible, and A* finds the shortest plans" in {
    val all = for { l <- List("L", "R"); a <- List("0", "1"); b <- List("0", "1") } yield l + a + b
    val hStar = all.map(s => s -> Exercises03Partial.bfs(new Physical(s)).map(_.size).getOrElse(Int.MaxValue)).toMap
    val h     = (belief: List[String]) => belief.map(hStar).max.toDouble
    List(all, List("L11", "R11"), List("L10", "R01", "L00")).forall { initial =>
      val problem = new SensorlessVacuum(initial.sorted)
      val cost    = Exercises03Partial.bfs(problem).map(_.size)
      cost.exists(c => h(problem.initialState) <= c) &&
      Exercises03Partial.aStar(problem, h, "").map(_.cost) == cost
    } must beTrue
    Exercises03Partial.bfs(new SensorlessVacuum(all.sorted)).map(_.size) must beSome(4)
    // as in the community answer
    hStar.values.toList.sorted must beEqualTo(List(0, 0, 1, 1, 2, 2, 3, 3))
    h(all.sorted) must beEqualTo(3.0)
    (1 to all.size).flatMap(all.combinations).count { belief =>
      Exercises03Partial.bfs(new SensorlessVacuum(belief.sorted)).map(_.size.toDouble).contains(h(belief))
    } must beEqualTo(95)
  }

  // 4-Beyond-Classical-Search/ex_15
  "ch04_ex15: hill climbing stops at the bottom of a pocket, while LRTA* gets out and reaches the goal" in {
    val scene = new PocketScene
    HillClimbing(scene.value)(scene) must beEqualTo("P")
    val agent = new LRTAStarAgent[String, String, String](
      identity,
      scene.online,
      v => math.round(scene.distance(v, "G")).toDouble,
      "stop"
    )
    @scala.annotation.tailrec
    def walk(state: String, agentState: LRTAStarAgentState[String, String], steps: Int): (String, Int) =
      if (steps >= 50) (state, steps)
      else
        agent.agentFunction(state, agentState) match {
          case ("stop", _)  => (state, steps)
          case (next, upd)  => walk(next, upd, steps + 1)
        }
    val (end, steps) = walk("S", LRTAStarAgentState[String, String], 0)
    end must beEqualTo("G")
    steps must beLessThan(50)
  }

  // 4-Beyond-Classical-Search/ex_16
  "ch04_ex16: online DFS on the infinite grid runs away to the right, while online iterative deepening finds (1, -1)" in {
    val n     = 200
    val agent = new OnlineDFSAgent[(Int, Int), String, (Int, Int)](identity, plane, "stop")
    @scala.annotation.tailrec
    def walk(state: (Int, Int), agentState: OnlineDFSAgentState[String, (Int, Int)], steps: Int): (Int, Int) =
      if (steps >= n) state
      else
        agent.agentFunction(state, agentState) match {
          case ("stop", _) => state
          case (a, upd)    => walk(move(state, a), upd, steps + 1)
        }
    walk((0, 0), OnlineDFSAgentState[String, (Int, Int)], 0) must beEqualTo((n, 0))
    val actions = onlineDeepening(_ == ((1, -1)), n)
    actions.size must beLessThanOrEqualTo(n)
    actions.foldLeft((0, 0))(move) must beEqualTo((1, -1))
    // online DFS only walks along the positive x axis, as in the community answer
    (0 until 50).map(k => walk((0, 0), OnlineDFSAgentState[String, (Int, Int)], n - k)).toSet must
      beEqualTo((0 until 50).map(x => (x, 0)).toSet)
    // the complete agent visits (0, 0), (1, 0), (1, -1), as in the community answer: the walk without the steps
    // walked back
    val back = Map("right" -> "left", "left" -> "right", "up" -> "down", "down" -> "up")
    val path = actions.foldLeft(List.empty[String]) {
      case (a :: rest, b) if back(a) == b => rest
      case (stack, b)                     => b :: stack
    }
    path.reverse.scanLeft((0, 0))(move) must beEqualTo(List((0, 0), (1, 0), (1, -1)))
  }

  // 4-Beyond-Classical-Search/ex_15
  "ch04_ex15: on the scene of the figure the greedy walk to the vertex nearest the goal is 14% longer than the shortest" in {
    val polygons = List(
      List((1255.16, 585.992), (1073.1, 1214.09), (909.242, 585.992)),
      List((1592.2, 792.758), (1716.1, 221.57), (1979.44, 470.551)),
      List((1878.71, 672.465), (1878.71, 1491.73), (2402.12, 1491.73), (2402.12, 672.465)),
      List((281.148, 26.1602), (281.148, 422.141), (1532.79, 422.141), (1532.79, 26.1602)),
      List((221.973, 717.98), (656.637, 617.848), (893.313, 1136.71), (602.016, 1537.24), (146.875, 1127.61)),
      List((2677.48, 444.898), (2679.76, 133.121), (2424.87, 5.67969), (2179.1, 151.328), (2179.1, 442.621),
        (2461.29, 633.781)),
      List((2661.84, 1505.6), (2807.69, 1350.64), (2734.77, 584.961), (2470.41, 1387.1)),
      List((1590.6, 1537.33), (1809.38, 1309.44), (1280.67, 999.52), (1280.67, 1500.86))
    ).map(vertices => ConvexPolygon(vertices.map { case (x, y) => Point(x, y) }))
    val (s, g)   = (Point(165.02, 204.059), Point(2880.02, 1479.07))
    val points   = g :: polygons.flatMap(_.vertices)
    @scala.annotation.tailrec
    def greedy(state: Point, path: List[Point]): List[Point] =
      if (state == g || path.size > points.size) path.reverse
      else {
        val best = points.filter(q => q != state && PolygonNavigation.visible(polygons, state, q)).minBy(_.distance(g))
        greedy(best, best :: path)
      }
    val path = greedy(s, List(s))
    // as in the community answer: pentagon left and top vertices, quadrilateral top-left corner, top of the thin
    // quadrilateral, G; about 3816 against 3344
    path must beEqualTo(
      List(s, Point(146.875, 1127.61), Point(602.016, 1537.24), Point(1590.6, 1537.33), Point(2661.84, 1505.6), g)
    )
    val length   = path.zip(path.tail).map { case (a, b) => a.distance(b) }.sum
    val shortest = PolygonNavigation.shortestPath(polygons, s, g).map(_._2).getOrElse(Double.NaN)
    (math.round(length), math.round(shortest)) must beEqualTo((3816L, 3344L))
    math.round(100 * (length / shortest - 1)) must beEqualTo(14L)
  }

  // 4-Beyond-Classical-Search/ex_13
  "ch04_ex13: the 3x3 maze with unknown internal walls has 12 places for a wall and 36864 belief-free states" in {
    val squares = for { x <- (1 to 3).toList; y <- (1 to 3).toList } yield (x, y)
    val edges = for {
      a <- squares
      b <- squares
      if Ordering[(Int, Int)].lt(a, b) && math.abs(a._1 - b._1) + math.abs(a._2 - b._2) == 1
    } yield (a, b)
    edges.size must beEqualTo(12) // as in the community answer
    BigInt(2).pow(edges.size) must beEqualTo(BigInt(4096)) // as in the community answer
    squares.size * BigInt(2).pow(edges.size) must beEqualTo(BigInt(36864)) // as in the community answer
    squares.size * BigInt(3).pow(edges.size) must beEqualTo(BigInt(4782969)) // as in the community answer
    // the moves out of (1,1) that may be blocked by an internal wall
    val openMoves = List((1, 0), (-1, 0), (0, 1), (0, -1)).filter(d => squares.contains((1 + d._1, 1 + d._2)))
    (openMoves.size, 1 << openMoves.size) must beEqualTo((2, 4)) // as in the community answer
  }

  // 4-Beyond-Classical-Search/ex_14
  "ch04_ex14: the depth-first contingency plan of the 3x3 maze with unknown walls has 706 leaves and 2989 nodes" in {
    // as in the community answer: the depth-first contingency plan from (3,3) to (1,1) in the 3x3 maze with unknown
    // internal walls, trying Left, Down, Right, Up, over all 2^12 wall configurations
    val cells = for { x <- List(1, 2, 3); y <- List(1, 2, 3) } yield (x, y)
    val edges = cells.filter(_._1 < 3).map(c => (c, (c._1 + 1, c._2))) ++ cells.filter(_._2 < 3).map(c => (c, (c._1, c._2 + 1)))
    val moves = List((-1, 0), (0, -1), (1, 0), (0, 1))
    def run(walls: Set[Set[(Int, Int)]]): (List[List[(Int, Int)]], Int) = {
      def step(c: (Int, Int), m: (Int, Int)): (Int, Int) = (c._1 + m._1, c._2 + m._2)
      def legal(c: (Int, Int)): List[(Int, Int)] =
        moves.filter(m => cells.contains(step(c, m)) && !walls.contains(Set(c, step(c, m))))
      var c        = (3, 3)
      val visited  = mutable.Set(c)
      var path     = List(c)
      val percepts = mutable.ListBuffer(legal(c))
      var n        = 0
      var stuck    = false
      while (c != ((1, 1)) && !stuck) {
        legal(c).map(step(c, _)).find(!visited.contains(_)) match {
          case Some(next) =>
            c = next
            visited += c
            path = c :: path
          case None =>
            path = path.tail
            if (path.isEmpty) stuck = true else c = path.head
        }
        if (!stuck) {
          n += 1
          percepts += legal(c)
        }
      }
      (percepts.toList, n)
    }
    edges.size must beEqualTo(12)
    val runs = (0 until 4096).toList.map { bits =>
      run(edges.indices.filter(i => (bits >> i & 1) == 1).map(i => Set(edges(i)._1, edges(i)._2)).toSet)
    }
    val leaves = runs.map(_._1).toSet
    val nodes  = leaves.flatMap(p => (0 to p.size).map(p.take))
    leaves.map(_.head).size must beEqualTo(4)
    (leaves.size, nodes.size) must beEqualTo((706, 2989))
    runs.map(_._2).max must beEqualTo(14)
  }

  // 4-Beyond-Classical-Search/ex_12
  "ch04_ex12: the polygon-world agent localizes itself, takes shortest paths, and recovers from motion errors" in {
    import Exercises04Polygon._
    val (world, _, runs) = navigate(0.0, Replan, 12)
    (world.goalsReached, runs.size) must_== ((20, 20))
    world.performance must beCloseTo(1000.0 * 20 - world.distance, 1e-6)
    // each run is a shortest path from where the agent landed
    runs.forall {
      case (start, travelled) =>
        val best = PolygonNavigation.shortestPath(polygons, start, goal).get._2
        math.abs(travelled - best) < 1e-6 && travelled >= start.distance(goal) - 1e-9
    } must beTrue
    // with motion errors every recovery scheme still reaches the goal every time
    val results = List(GoBack, RejoinRoute, Replan).map { recovery =>
      val outcomes = (0 until 10).map(seed => navigate(0.3, recovery, seed.toLong))
      val reached  = outcomes.forall { case (w, _, _) => w.goalsReached == 20 && math.abs(w.performance - (1000.0 * 20 - w.distance)) < 1e-6 }
      // the runs in which the agent overcomes two motion errors
      val twoErrors = outcomes.map {
        case (_, agent, _) =>
          agent.log.foldLeft(List(0)) { (counts, entry) =>
            if (entry == "at the goal") 0 :: counts
            else if (entry.startsWith("motion error")) (counts.head + 1) :: counts.tail
            else counts
          }.count(_ >= 2)
      }.sum
      (recovery, (reached, twoErrors, outcomes.map(_._1.distance).sum))
    }.toMap
    results.values.forall(r => r._1 && r._2 > 0) must beTrue
    // going back to where the error happened costs more than replanning from where one is
    results(Replan)._3 must beLessThan(results(GoBack)._3)
  }
}

object Exercises04Spec {

  /** The complete-state formulation of n queens: the row of the queen of each column; a move changes one row. */
  final class CompleteStateQueens(val initialState: Vector[Int]) extends Problem[Vector[Int], (Int, Int)] {
    val n: Int                                   = initialState.size
    def isGoalState(state: Vector[Int]): Boolean = attackingPairs(state) == 0
    def actions(state: Vector[Int]): List[(Int, Int)] =
      for { column <- (0 until n).toList; row <- (0 until n).toList if row != state(column) } yield (column, row)
    def result(state: Vector[Int], action: (Int, Int)): Vector[Int]                    = state.updated(action._1, action._2)
    def stepCost(state: Vector[Int], action: (Int, Int), childPrime: Vector[Int]): Int = 1
    def value(state: Vector[Int]): Double                                             = -attackingPairs(state).toDouble
  }

  def attackingPairs(state: Vector[Int]): Int =
    (for {
      i <- state.indices
      j <- (i + 1) until state.size
      if state(i) == state(j) || math.abs(state(i) - state(j)) == j - i
    } yield (i, j)).size

  def randomQueens(random: Random): Vector[Int] = Vector.fill(8)(random.nextInt(8))

  def successors[S, A](problem: Problem[S, A], state: S): List[S] = problem.actions(state).map(problem.result(state, _))

  /** Tours of the cities as permutations starting anywhere; an action swaps two positions. */
  final class TourSwaps(distances: Vector[Vector[Double]], val initialState: Vector[Int])
      extends Problem[Vector[Int], (Int, Int)] {
    def isGoalState(state: Vector[Int]): Boolean = false
    def actions(state: Vector[Int]): List[(Int, Int)] =
      for { i <- state.indices.toList; j <- state.indices.toList if i < j } yield (i, j)
    def result(state: Vector[Int], action: (Int, Int)): Vector[Int] =
      state.updated(action._1, state(action._2)).updated(action._2, state(action._1))
    def stepCost(state: Vector[Int], action: (Int, Int), childPrime: Vector[Int]): Int = 1
    def length(tour: Vector[Int]): Double =
      tour.indices.map(i => distances(tour(i))(tour((i + 1) % tour.size))).sum
    def value(tour: Vector[Int]): Double = -length(tour)
  }

  def goal(state: VacuumState): Boolean = state.a == Clean && state.b == Clean

  /** The belief states reachable from a belief by the sensorless predictions of the erratic vacuum world. */
  def reachableBeliefs(initial: Set[VacuumState]): Set[Set[VacuumState]] = {
    @scala.annotation.tailrec
    def loop(frontier: List[Set[VacuumState]], reached: Set[Set[VacuumState]]): Set[Set[VacuumState]] =
      frontier match {
        case Nil => reached
        case belief :: rest =>
          val next = ErraticVacuumWorld.allActions
            .map(action => belief.flatMap(ErraticVacuumWorld.results(_, action)))
            .filterNot(reached.contains)
            .distinct
          loop(rest ++ next, reached ++ next)
      }
    loop(List(initial), Set(initial))
  }
}

/** The problems and the algorithms of the exercises of chapter 4 that the library does not have. */
object Exercises04Partial {
  import ErraticVacuumWorld.{Clean, VacuumAction, VacuumState, allActions, results}

  /** A conditional plan: done, or an action followed by a plan for each of its outcomes. */
  sealed trait Plan
  case object Done                                                     extends Plan
  final case class Then(action: VacuumAction, next: Map[VacuumState, Plan]) extends Plan

  def isGoal(s: VacuumState): Boolean = s.a == Clean && s.b == Clean

  def planWorks(state: VacuumState, plan: Plan): Boolean = plan match {
    case Done             => isGoal(state)
    case Then(action, next) => results(state, action).forall(s => next.get(s).exists(planWorks(s, _)))
  }

  /** AND-OR search that remembers the plan of every state it solves and reuses it. */
  def andOrWithTable(start: VacuumState): (Option[Plan], Map[VacuumState, Plan]) = {
    val solved = mutable.Map.empty[VacuumState, Plan]
    def orSearch(state: VacuumState, path: List[VacuumState]): Option[Plan] =
      if (isGoal(state)) Some(Done)
      else if (solved.contains(state)) solved.get(state)
      else if (path.contains(state)) None
      else
        allActions.iterator.map { action =>
          andSearch(results(state, action), state :: path).map(next => Then(action, next): Plan)
        }.collectFirst { case Some(plan) =>
          solved(state) = plan
          plan
        }
    def andSearch(states: List[VacuumState], path: List[VacuumState]): Option[Map[VacuumState, Plan]] =
      states.foldLeft(Option(Map.empty[VacuumState, Plan])) { (acc, s) =>
        acc.flatMap(m => orSearch(s, path).map(p => m.updated(s, p)))
      }
    val plan = orSearch(start, Nil)
    (plan, solved.toMap)
  }

  val tagAction: ClassTag[VacuumAction] = classTag[VacuumAction]
  val tagState: ClassTag[VacuumState]   = classTag[VacuumState]

  object erraticSearch extends AndOrGraphSearch[VacuumAction, VacuumState] {
    implicit val aCT: ClassTag[VacuumAction] = tagAction
    implicit val sCT: ClassTag[VacuumState]  = tagState
  }

  /** The slippery vacuum world: the location and the dirt of A and B; a move may fail and leave the agent there. */
  type Slippery = (String, Boolean, Boolean)

  val slipperyActions: List[String] = List("Suck", "Left", "Right")

  def slipperyGoal(s: Slippery): Boolean = !s._2 && !s._3

  def slipperyResults(s: Slippery, action: String): List[Slippery] = {
    val (location, a, b) = s
    action match {
      case "Suck" => List(if (location == "A") (location, false, b) else (location, a, false))
      case _ =>
        val to = if (action == "Left") "A" else "B"
        if (to == location) List(s) else List((to, a, b), s)
    }
  }

  /** Whether AND-OR search finds an acyclic plan: a cycle in a branch is a failure. */
  def acyclicSlippery(s: Slippery, path: List[Slippery]): Boolean =
    slipperyGoal(s) || (!path.contains(s) &&
      slipperyActions.exists(a => slipperyResults(s, a).forall(o => acyclicSlippery(o, s :: path))))

  /** Strong cyclic planning: a state gets an action whose outcomes are itself or states already labeled, at least
    * one of them labeled, and its distance is one more than the nearest labeled outcome.
    */
  def cyclicPolicy: (Map[Slippery, String], Map[Slippery, Int]) = {
    val states = for { l <- List("A", "B"); a <- List(false, true); b <- List(false, true) } yield (l, a, b)
    @scala.annotation.tailrec
    def loop(policy: Map[Slippery, String], distance: Map[Slippery, Int]): (Map[Slippery, String], Map[Slippery, Int]) = {
      val labeled = states.filterNot(distance.contains).flatMap { s =>
        slipperyActions.iterator.map(a => (a, slipperyResults(s, a))).collectFirst {
          case (a, outs) if outs.exists(distance.contains) && outs.forall(o => o == s || distance.contains(o)) =>
            (s, a, 1 + outs.filter(distance.contains).map(distance).min)
        }
      }
      if (labeled.isEmpty) (policy, distance)
      else loop(policy ++ labeled.map(l => l._1 -> l._2), distance ++ labeled.map(l => l._1 -> l._3))
    }
    loop(Map.empty, states.filter(slipperyGoal).map(_ -> 0).toMap)
  }

  /** The deterministic two-square vacuum world, a state like "L10": the location, then the dirt of A and B. */
  def vacuumResult(s: String, action: String): String = action match {
    case "Left"  => "L" + s.drop(1)
    case "Right" => "R" + s.drop(1)
    case _       => if (s.head == 'L') s.head.toString + "0" + s(2) else s.take(2) + "0"
  }

  final class Physical(val initialState: String) extends Problem[String, String] {
    def isGoalState(state: String): Boolean                        = state.endsWith("00")
    def actions(state: String): List[String]                       = List("Left", "Right", "Suck")
    def result(state: String, action: String): String              = vacuumResult(state, action)
    def stepCost(state: String, action: String, childPrime: String): Int = 1
  }

  /** The sensorless problem: the belief state is the sorted list of the possible physical states. */
  final class SensorlessVacuum(val initialState: List[String]) extends Problem[List[String], String] {
    def isGoalState(state: List[String]): Boolean = state.forall(_.endsWith("00"))
    def actions(state: List[String]): List[String] = List("Left", "Right", "Suck")
    def result(state: List[String], action: String): List[String] =
      state.map(vacuumResult(_, action)).distinct.sorted
    def stepCost(state: List[String], action: String, childPrime: List[String]): Int = 1
  }

  /** A U-shaped obstacle opening towards the start S: P is the bottom of the pocket, and the way to the goal G
    * goes around it through A and B.
    */
  final class PocketScene extends Problem[String, String] {
    val at: Map[String, (Int, Int)]     = Map("S" -> ((0, 0)), "P" -> ((5, 0)), "A" -> ((2, 5)), "B" -> ((8, 5)), "G" -> ((10, 0)))
    val edges: Map[String, List[String]] =
      Map("S" -> List("P", "A"), "P" -> List("S"), "A" -> List("S", "B"), "B" -> List("A", "G"), "G" -> List("B"))
    def distance(v: String, w: String): Double =
      math.hypot((at(v)._1 - at(w)._1).toDouble, (at(v)._2 - at(w)._2).toDouble)
    def value(v: String): Double                                  = -distance(v, "G")
    def initialState: String                                      = "S"
    def isGoalState(state: String): Boolean                       = state == "G"
    def actions(state: String): List[String]                      = edges(state)
    def result(state: String, action: String): String            = action
    def stepCost(state: String, action: String, childPrime: String): Int = 1
    val online: OnlineSearchProblem[String, String] = new OnlineSearchProblem[String, String] {
      def actions(s: String): List[String]                     = edges(s)
      def isGoalState(s: String): Boolean                      = s == "G"
      def stepCost(s: String, a: String, sPrime: String): Double = distance(s, sPrime)
    }
  }

  val compass: List[(String, (Int, Int))] =
    List("right" -> ((1, 0)), "up" -> ((0, 1)), "left" -> ((-1, 0)), "down" -> ((0, -1)))

  def move(p: (Int, Int), action: String): (Int, Int) = {
    val (dx, dy) = compass.toMap.apply(action)
    (p._1 + dx, p._2 + dy)
  }

  implicit val pointEqv: Eqv[(Int, Int)] = new Eqv[(Int, Int)] {
    def eqv(a1: (Int, Int), a2: (Int, Int)): Boolean = a1 == a2
  }

  /** The infinite grid, whose goal (1, -1) online DFS never finds trying right, up, left and down in this order. */
  val plane: OnlineSearchProblem[String, (Int, Int)] = new OnlineSearchProblem[String, (Int, Int)] {
    def actions(s: (Int, Int)): List[String]                         = compass.map(_._1)
    def isGoalState(s: (Int, Int)): Boolean                          = s == ((1, -1))
    def stepCost(s: (Int, Int), a: String, sPrime: (Int, Int)): Double = 1.0
  }

  /** Online iterative deepening: depth-bounded DFS from the start, walking back after each branch; the actions
    * walked until the goal, or until more than limit of them.
    */
  def onlineDeepening(goal: ((Int, Int)) => Boolean, limit: Int): List[String] = {
    val back = Map("right" -> "left", "left" -> "right", "up" -> "down", "down" -> "up")
    val out  = mutable.ListBuffer.empty[String]
    def dls(position: (Int, Int), depth: Int, onPath: Set[(Int, Int)]): Boolean =
      if (goal(position)) true
      else if (depth == 0 || out.size > limit) false
      else
        compass.exists {
          case (a, _) =>
            val next = move(position, a)
            !onPath.contains(next) && {
              out += a
              dls(next, depth - 1, onPath + next) || {
                out += back(a)
                false
              }
            }
        }
    Iterator.from(0).find(d => out.size > limit || dls((0, 0), d, Set((0, 0))))
    out.toList
  }
}

/** The polygon world of exercise 4.12: the obstacles of exercise 3.9, with the goal in the top right corner. */
object Exercises04Polygon {

  val polygons: List[ConvexPolygon] = List(
    ConvexPolygon(List(Point(2, 1), Point(4, 1), Point(4, 4), Point(2, 4))),
    ConvexPolygon(List(Point(5, 2), Point(7, 3), Point(6, 6))),
    ConvexPolygon(List(Point(1, 5), Point(3, 5), Point(3, 7), Point(1, 7)))
  )

  val goal: Point = Point(8, 7)

  /** Run the agent until it has reached the goal the given number of times; the final states of the world and of
    * the agent and, for each run, the start and the distance travelled.
    */
  def navigate(
      error: Double,
      recovery: Recovery,
      seed: Long,
      episodes: Int = 20,
      maxSteps: Int = 1000
  ): (PolygonWorldState, PolygonAgentState, List[(Point, Double)]) = {
    val world   = PolygonWorld(polygons, goal, error = error)
    val program = new PolygonNavigationAgentProgram(polygons, goal, recovery)
    val random  = new Random(seed)
    @tailrec def loop(
        s: PolygonWorldState,
        agent: PolygonAgentState,
        runs: List[(Point, Double)],
        start: Point,
        travelled: Double,
        n: Int
    ): (PolygonWorldState, PolygonAgentState, List[(Point, Double)]) =
      if (s.goalsReached == episodes || n == 0) (s, agent, runs.reverse)
      else {
        val (action, next) = program.agentFunction(world.percept(s), agent)
        val after          = world.execute(s, action, random)
        if (after.goalsReached > s.goalsReached)
          loop(after, next, (start, after.distance - travelled) :: runs, after.agent, after.distance, n - 1)
        else loop(after, next, runs, start, travelled, n - 1)
      }
    val initial = world.initialState(random)
    loop(initial, program.initialState, Nil, initial.agent, 0.0, maxSteps)
  }
}
