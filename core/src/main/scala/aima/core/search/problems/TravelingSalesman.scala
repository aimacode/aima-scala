package aima.core.search.problems

import aima.core.search.Problem

/** The traveling salesperson problem (section 3.2.2 of the 3rd and 4th edition), as aima-python's TravelingSalesman:
  * find the shortest tour that starts from a city, visits every other city exactly once and returns to the start.
  * The cities are 0 to n - 1 with the distances of a symmetric matrix; a state is the list of the cities visited so
  * far, starting with the start city, and an action is the next city to visit: one not visited yet or, once all of
  * them are, the start city.
  *
  * @author Donato Meoli
  */
final class TravelingSalesmanProblem(val distances: Vector[Vector[Int]], val start: Int = 0)
    extends Problem[List[Int], Int] {

  val cities: List[Int] = distances.indices.toList

  def initialState: List[Int] = List(start)

  def actions(state: List[Int]): List[Int] =
    if (state.size > cities.size) Nil
    else if (state.size == cities.size) List(start)
    else cities.filterNot(state.contains)

  def result(state: List[Int], action: Int): List[Int] = state :+ action

  def isGoalState(state: List[Int]): Boolean = state.size == cities.size + 1 && state.last == start

  def stepCost(state: List[Int], action: Int, childPrime: List[Int]): Int = distances(state.last)(action)

  /** The length of a tour, or of a partial one. */
  def tourLength(state: List[Int]): Int = state.zip(state.drop(1)).map { case (a, b) => distances(a)(b) }.sum

  /** An admissible heuristic: the weight of a minimum spanning tree (by Prim's algorithm) over the current city, the
    * cities not visited yet and the start city, which the rest of the tour has to connect.
    */
  def mstHeuristic(state: List[Int]): Double =
    if (isGoalState(state)) 0.0
    else {
      val nodes = (state.last :: start :: cities.filterNot(state.contains)).distinct
      @scala.annotation.tailrec
      def prim(inTree: Set[Int], weight: Int): Int = {
        val outside = nodes.filterNot(inTree.contains)
        if (outside.isEmpty) weight
        else {
          val (next, cost) = (for { a <- inTree.toList; b <- outside } yield (b, distances(a)(b))).minBy(_._2)
          prim(inTree + next, weight + cost)
        }
      }
      prim(Set(nodes.head), 0).toDouble
    }
}
