package aima.core.search.problems

import aima.core.search.CostNode
import aima.core.search.informed.AStarSearch
import org.specs2.mutable.Specification

import scala.reflect.{ClassTag, classTag}

/**
 * @author Donato Meoli
 */
class TravelingSalesmanSpec extends Specification {

  val tourTag: ClassTag[CostNode[List[Int], Int]] = classTag[CostNode[List[Int], Int]]

  object tspAStar extends AStarSearch[List[Int], Int] {
    override implicit val nCT: ClassTag[CostNode[List[Int], Int]] = tourTag
  }

  // the tours of these four cities have lengths 95, 95 and 80, the shortest being 0-1-3-2-0 (or its reverse)
  val tsp = new TravelingSalesmanProblem(
    Vector(
      Vector(0, 10, 15, 20),
      Vector(10, 0, 35, 25),
      Vector(15, 35, 0, 30),
      Vector(20, 25, 30, 0)
    )
  )

  "a tour of a single city must go back to it at no cost" in {
    val one  = new TravelingSalesmanProblem(Vector(Vector(0)))
    val tour = tspAStar.search(one, (_: List[Int]) => 0.0, -1)
    (tour must beSome(List(0))) and (one.tourLength(List(0, 0)) must_== 0)
  }

  "the actions must visit the unvisited cities, and then return to the start" in {
    (tsp.actions(List(0)) must_== List(1, 2, 3)) and
      (tsp.actions(List(0, 2)) must_== List(1, 3)) and
      (tsp.actions(List(0, 2, 1, 3)) must_== List(0)) and
      (tsp.actions(List(0, 2, 1, 3, 0)) must beEmpty) and
      (tsp.isGoalState(List(0, 2, 1, 3, 0)) must beTrue) and
      (tsp.isGoalState(List(0, 2, 1, 3)) must beFalse)
  }

  "the tour length must add up the distances, and the MST heuristic must not overestimate" in {
    (tsp.tourLength(List(0, 1, 2, 3, 0)) must_== 95) and
      (tsp.mstHeuristic(List(0)) must_== 45.0) and
      (tsp.mstHeuristic(List(0, 1, 3, 2)) must_== 15.0) and
      (tsp.mstHeuristic(List(0, 1, 3, 2, 0)) must_== 0.0)
  }

  "A* with the MST heuristic must find the shortest tour" in {
    val node = tspAStar.searchNode(tsp, tsp.mstHeuristic, -1)
    (node.map(_.cost) must_== Some(80)) and
      (node.map(n => tsp.tourLength(n.state)) must_== Some(80)) and
      (List(List(0, 1, 3, 2, 0), List(0, 2, 3, 1, 0)).contains(node.map(_.state).getOrElse(Nil)) must beTrue)
  }
}
