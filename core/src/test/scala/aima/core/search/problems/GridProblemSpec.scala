package aima.core.search.problems

import aima.core.search.CostNode
import aima.core.search.informed.AStarSearch
import org.specs2.mutable.Specification

import scala.reflect.{ClassTag, classTag}

/**
 * @author Donato Meoli
 */
class GridProblemSpec extends Specification {

  val cellTag: ClassTag[CostNode[(Int, Int), String]] = classTag[CostNode[(Int, Int), String]]

  object gridAStar extends AStarSearch[(Int, Int), String] {
    override implicit val nCT: ClassTag[CostNode[(Int, Int), String]] = cellTag
  }

  // a wall on the column x = 2 from y = 0 to 3: from (0, 0) to (4, 0) one goes up to y = 4 and down again
  val walled = new GridProblem((0, 0), (4, 0), 5, 5, (0 to 3).map(y => (2, y)).toSet)

  "the moves must stay on the grid and off the obstacles" in {
    (walled.actions((0, 0)) must_== List("N", "E")) and
      (walled.actions((1, 1)) must_== List("W", "N", "S")) and
      (walled.result((1, 1), "N") must_== ((1, 2))) and
      (walled.passable((2, 4)) must beTrue) and
      (walled.passable((2, 3)) must beFalse) and
      (walled.manhattanDistance((0, 0)) must_== 4.0)
  }

  "A* must go around the wall in 12 steps through passable cells" in {
    val node = gridAStar.searchNode(walled, walled.manhattanDistance, "")
    val cells = node.toList.flatMap { n =>
      gridAStar.solution(n).scanLeft(walled.initialState)(walled.result)
    }
    (node.map(_.cost) must_== Some(12)) and
      (cells.forall(walled.passable) must beTrue) and
      (cells.lastOption must_== Some((4, 0)))
  }

  "a goal walled off on every side must be unreachable" in {
    val boxed = new GridProblem((0, 0), (4, 4), 5, 5, Set((3, 4), (4, 3)))
    gridAStar.search(boxed, boxed.manhattanDistance, "") must_== None
  }

  "A* must find the empty path when the start is the goal" in {
    gridAStar.search(new GridProblem((1, 1), (1, 1), 3, 3), _ => 0.0, "") must beSome(List.empty[String])
  }

  "A* must fail when the goal is walled in" in {
    val enclosed = new GridProblem((0, 0), (4, 4), 5, 5, Set((3, 4), (4, 3)))
    gridAStar.search(enclosed, enclosed.manhattanDistance, "") must beNone
  }

  "a grid of a single cell has no moves" in {
    new GridProblem((0, 0), (0, 0), 1, 1).actions((0, 0)) must beEmpty
  }
}
