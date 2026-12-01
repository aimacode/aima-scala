package aima.core.environment.polygon

import org.specs2.mutable.Specification

import scala.util.Random

/**
  * @author Donato Meoli
  */
class PolygonWorldSpec extends Specification {

  private val square   = ConvexPolygon(List(Point(2, 1), Point(4, 1), Point(4, 4), Point(2, 4)))
  private val triangle = ConvexPolygon(List(Point(5, 2), Point(7, 3), Point(6, 6)))
  private val goal     = Point(8, 7)

  "a convex polygon" should {
    "tell where a segment enters it, and not count touching as entering" in {
      square.entry(Point(0, 2), Point(6, 2)).map(_ * 6) must beSome(beCloseTo(2.0, 1e-6))
      square.entry(Point(0, 1), Point(6, 1)) must beNone
      square.entry(Point(2, 0), Point(4, 5)).isDefined must beTrue
      square.entry(Point(0, 0), Point(1, 5)) must beNone
      // the same either way round
      ConvexPolygon(square.vertices.reverse).entry(Point(0, 2), Point(6, 2)).isDefined must beTrue
    }
    "contain the points strictly inside it" in {
      square.contains(Point(3, 2)) must beTrue
      square.contains(Point(2, 2)) must beFalse
      triangle.contains(Point(6, 4)) must beTrue
    }
  }

  "the shortest path among polygons" should {
    "go straight when the goal is visible, and round a corner otherwise" in {
      PolygonNavigation.shortestPath(List(square), Point(0, 0), Point(1, 5)) must beSome((List(Point(1, 5)), math.hypot(1, 5)))
      val (path, length) = PolygonNavigation.shortestPath(List(square), Point(0, 2), Point(6, 2)).get
      path must_== List(Point(2, 1), Point(4, 1), Point(6, 2))
      length must beCloseTo(2 * math.hypot(2, 1) + 2, 1e-9)
    }
  }

  "the polygon world" should {
    "perceive the visible vertices, move the agent and pay the distance" in {
      val world = PolygonWorld(List(square, triangle), goal)
      val s     = PolygonWorldState(Point(0, 0), 0, 0.0, 0.0)
      world.percept(s).map(_ + s.agent).toSet must_== world.visibleVertices(Point(0, 0)).toSet
      world.percept(s) must contain(Point(2, 1))
      val moved = world.execute(s, Point(6, 2), new Random(1L))
      // the agent stops where it meets the square
      moved.agent.x must beCloseTo(3.0, 1e-6)
      moved.distance must beCloseTo(math.hypot(3, 1), 1e-6)
      moved.performance must_== -moved.distance
    }
    "reward the agent at the goal and move it elsewhere" in {
      val world = PolygonWorld(List(square, triangle), goal)
      val s     = world.execute(PolygonWorldState(goal, 0, 5.0, -5.0), Point(0, 0), new Random(2L))
      (s.goalsReached, s.performance) must_== ((1, 995.0))
      List(square, triangle).exists(_.contains(s.agent)) must beFalse
    }
  }

  "the polygon navigation agent" should {
    "localize itself from the percept and head along the shortest path" in {
      val world   = PolygonWorld(List(square, triangle), goal)
      val program = new PolygonNavigationAgentProgram(List(square, triangle), goal)
      val start   = Point(0.5, 0.5)
      program.localize(world.percept(PolygonWorldState(start, 0, 0.0, 0.0))).map(_.distance(start)) must
        beSome(beLessThan(1e-9))
      val (action, state) = program.agentFunction(world.percept(PolygonWorldState(start, 0, 0.0, 0.0)), program.initialState)
      val shortest        = PolygonNavigation.shortestPath(List(square, triangle), start, goal).get._1
      (start + action).distance(shortest.head) must beLessThan(1e-9)
      state.route.size must_== shortest.size - 1
    }
  }
}
