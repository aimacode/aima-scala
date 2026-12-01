package aima.core.environment.polygon

import aima.core.agent.StatelessAgent

import scala.annotation.tailrec
import scala.collection.mutable
import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/** A point, or a vector, of the plane. */
final case class Point(x: Double, y: Double) {
  def +(o: Point): Point            = Point(x + o.x, y + o.y)
  def -(o: Point): Point            = Point(x - o.x, y - o.y)
  def *(t: Double): Point           = Point(x * t, y * t)
  def distance(o: Point): Double    = math.hypot(x - o.x, y - o.y)
  override def toString: String     = f"($x%.3f, $y%.3f)"
}

/**
  * A convex polygonal obstacle, given by its vertices in order (either way round).
  *
  * @author Donato Meoli
  */
final case class ConvexPolygon(vertices: List[Point]) {

  /** The sides, as pairs of consecutive vertices. */
  val edges: List[(Point, Point)] = vertices.zip(vertices.tail :+ vertices.head)

  /** 1 if the vertices go counterclockwise, -1 otherwise. */
  val orientation: Double = if (edges.map { case (a, b) => a.x * b.y - b.x * a.y }.sum > 0) 1.0 else -1.0

  /** The fraction t of the segment from p to q at which it first enters the interior of the polygon, if it does
    * (touching a side or a vertex is not entering): p + t (q - p) is inside iff a + t b &gt; 0 for every side, as in
    * the clipping of Cyrus and Beck.
    */
  def entry(p: Point, q: Point, eps: Double = 1e-9): Option[Double] = {
    val d = q - p
    edges
      .foldLeft(Option((0.0, 1.0))) {
        case (None, _) => None
        case (Some((lo, hi)), (v1, v2)) =>
          val e = v2 - v1
          val a = orientation * (e.x * (p.y - v1.y) - e.y * (p.x - v1.x))
          val b = orientation * (e.x * d.y - e.y * d.x)
          if (math.abs(b) < 1e-12) { if (a <= eps) None else Some((lo, hi)) }
          else if (b > 0) Some((math.max(lo, (eps - a) / b), hi))
          else Some((lo, math.min(hi, (eps - a) / b)))
      }
      .collect { case (lo, hi) if lo < hi - 1e-9 => lo }
  }

  /** Is the point strictly inside the polygon? */
  def contains(point: Point): Boolean =
    edges.forall {
      case (v1, v2) => orientation * ((v2.x - v1.x) * (point.y - v1.y) - (v2.y - v1.y) * (point.x - v1.x)) > 1e-9
    }
}

/**
  * The shortest path between two points of a plane with convex polygonal obstacles (exercise 3.9 of the 3rd
  * edition): it goes from the start to the goal through vertices of the obstacles, each visible from the one before,
  * so A* searches the visibility graph of the start, the goal and the vertices, with the straight-line distance to
  * the goal as heuristic.
  */
object PolygonNavigation {

  /** Can one go from p to q in a straight line without entering an obstacle? */
  def visible(obstacles: List[ConvexPolygon], p: Point, q: Point): Boolean = obstacles.forall(_.entry(p, q).isEmpty)

  /** The points after the start on a shortest path to the goal, and its length. */
  def shortestPath(obstacles: List[ConvexPolygon], start: Point, goal: Point): Option[(List[Point], Double)] = {
    val points = goal :: obstacles.flatMap(_.vertices)
    type Entry = (Double, Double, Point, List[Point])
    val frontier = mutable.PriorityQueue.empty[Entry](Ordering.by[Entry, Double](_._1).reverse)
    val best     = mutable.Map(start -> 0.0)
    frontier.enqueue((start.distance(goal), 0.0, start, Nil))
    @tailrec def search(): Option[(List[Point], Double)] =
      if (frontier.isEmpty) None
      else {
        val (_, g, p, path) = frontier.dequeue()
        if (p == goal) Some((path.reverse, g))
        else {
          if (g <= best(p))
            points.filter(q => q != p && visible(obstacles, p, q)).foreach { q =>
              val cost = g + p.distance(q)
              if (cost < best.getOrElse(q, Double.PositiveInfinity)) {
                best(q) = cost
                frontier.enqueue((cost + q.distance(goal), cost, q, q :: path))
              }
            }
          search()
        }
      }
    search()
  }
}

/** The state of the [[PolygonWorld]]: where the agent is, the goals it reached, the distance it travelled and its
  * performance.
  */
final case class PolygonWorldState(agent: Point, goalsReached: Int, distance: Double, performance: Double)

/**
  * The navigation problem of exercise 3.9 as an environment (exercise 4.12 of the 3rd edition): convex polygonal
  * obstacles in a width &times; height rectangle and a fixed goal. The percept is the list of the positions,
  * relative to the agent, of the visible vertices, and an action is a vector: the agent moves along it until it first
  * meets an obstacle. With probability error the agent ends instead at another visible vertex chosen at random (or
  * does not move, if there is none). An agent at the goal that returns the zero vector gains 1000 and is moved to a
  * random point outside the obstacles; every unit of distance costs 1.
  *
  * @author Donato Meoli
  */
final case class PolygonWorld(
    obstacles: List[ConvexPolygon],
    goal: Point,
    width: Double = 10.0,
    height: Double = 10.0,
    error: Double = 0.0
) {
  val vertices: List[Point] = obstacles.flatMap(_.vertices)

  def visibleVertices(p: Point): List[Point] = vertices.filter(PolygonNavigation.visible(obstacles, p, _))

  /** A random point that is not inside an obstacle. */
  def randomLocation(random: Random): Point =
    Iterator
      .continually(Point(random.nextDouble() * width, random.nextDouble() * height))
      .filterNot(p => obstacles.exists(_.contains(p)))
      .next()

  def initialState(random: Random): PolygonWorldState = PolygonWorldState(randomLocation(random), 0, 0.0, 0.0)

  /** The visible vertices, relative to the agent. */
  def percept(s: PolygonWorldState): List[Point] = visibleVertices(s.agent).map(_ - s.agent)

  def execute(s: PolygonWorldState, action: Point, random: Random): PolygonWorldState =
    if (action == Point(0.0, 0.0)) {
      if (s.agent.distance(goal) < 1e-6)
        PolygonWorldState(randomLocation(random), s.goalsReached + 1, s.distance, s.performance + 1000.0)
      else s
    } else {
      val p      = s.agent
      val target = p + action
      val q =
        if (random.nextDouble() < error) {
          val others = visibleVertices(p).filter(v => v.distance(target) > 1e-6 && v != p)
          if (others.isEmpty) p else others(random.nextInt(others.size))
        } else target
      val t           = (1.0 :: obstacles.flatMap(_.entry(p, q))).min
      val destination = p + (q - p) * t
      val travelled   = p.distance(destination)
      s.copy(agent = destination, distance = s.distance + travelled, performance = s.performance - travelled)
    }
}

/** How the [[PolygonNavigationAgentProgram]] recovers from a motion error. */
sealed trait Recovery

/** Go back to where the failed move started and resume the old plan. */
case object GoBack extends Recovery

/** Head for the closest point of the old route and resume from there. */
case object RejoinRoute extends Recovery

/** Plan a new route to the goal. */
case object Replan extends Recovery

/** The state of the [[PolygonNavigationAgentProgram]]: where it believes it is, the points still to visit, where the
  * last move should have taken it and where that move started, and its commentary.
  */
final case class PolygonAgentState(
    position: Option[Point],
    route: List[Point],
    expected: Option[Point],
    previous: Option[Point],
    log: Vector[String]
)

/**
  * A problem-solving agent for the [[PolygonWorld]] (exercise 4.12 of the 3rd edition). It knows the obstacles and
  * the goal but not its own position, which it finds by matching the percept (the visible vertices, relative to
  * itself) with the map; it then follows the shortest path to the goal, and at the goal returns the zero vector.
  * When it finds itself where it did not plan to be (a motion error), it recovers by the given scheme.
  *
  * @author Donato Meoli
  */
final class PolygonNavigationAgentProgram(
    obstacles: List[ConvexPolygon],
    goal: Point,
    recovery: Recovery = Replan,
    tolerance: Double = 1e-6
) extends StatelessAgent[List[Point], Point, PolygonAgentState] {

  private val vertices = obstacles.flatMap(_.vertices)

  def initialState: PolygonAgentState = PolygonAgentState(None, Nil, None, None, Vector.empty)

  /** The position p from which the vertices visible, relative to p, are exactly the percept (each location is
    * assumed to have a different view).
    */
  def localize(percept: List[Point]): Option[Point] =
    percept.sortBy(v => (v.x, v.y)) match {
      case Nil => None
      case seen @ first :: _ =>
        vertices.iterator.map(_ - first).find { p =>
          val view = vertices.filter(PolygonNavigation.visible(obstacles, p, _)).map(_ - p).sortBy(v => (v.x, v.y))
          view.size == seen.size && view.zip(seen).forall { case (a, b) => a.distance(b) < tolerance }
        }
    }

  /** The points after start on the shortest path from start to the target. */
  def path(start: Point, target: Point): List[Point] =
    PolygonNavigation.shortestPath(obstacles, start, target).fold(List.empty[Point])(_._1)

  private def at(p: Point, q: Point): Boolean = p.distance(q) < tolerance

  /** The route after a motion error that put the agent in position instead of expected. */
  def recover(position: Point, expected: Point, state: PolygonAgentState): List[Point] = {
    val old = expected :: state.route
    recovery match {
      case GoBack => path(position, state.previous.getOrElse(position)) ++ old
      case RejoinRoute =>
        val closest = old.indices.minBy(i => position.distance(old(i)))
        path(position, old(closest)) ++ old.drop(closest + 1)
      case Replan => path(position, goal)
    }
  }

  override val agentFunction: AgentFunction = { (percept, state) =>
    val position = localize(percept).orElse(state.position).getOrElse(Point(0.0, 0.0))
    if (at(position, goal))
      (Point(0.0, 0.0), PolygonAgentState(Some(position), Nil, None, None, state.log :+ "at the goal"))
    else {
      val (route, log) = state.expected match {
        case Some(e) if !at(position, e) =>
          (recover(position, e, state), state.log :+ s"motion error: at $position instead of $e, $recovery")
        case _ => (state.route, state.log)
      }
      val (planned, commentary) =
        if (route.nonEmpty) (route, log) else (path(position, goal), log :+ s"localized at $position, planning")
      planned match {
        case next :: rest => (next - position, PolygonAgentState(Some(position), rest, Some(next), Some(position), commentary))
        case Nil          => (Point(0.0, 0.0), PolygonAgentState(Some(position), Nil, None, None, commentary))
      }
    }
  }
}
