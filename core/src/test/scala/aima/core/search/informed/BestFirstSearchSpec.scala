package aima.core.search.informed

import aima.core.search.CostNode
import aima.core.search.problems.EightPuzzle._
import aima.core.search.problems.Romania._
import org.specs2.mutable.Specification

import scala.reflect.{ClassTag, classTag}

/**
 * @author Donato Meoli
 */
class BestFirstSearchSpec extends Specification {

  type RomaniaNode = CostNode[RomaniaState, RomaniaAction]
  type PuzzleNode  = CostNode[Vector[Int], Move]

  val puzzleTag: ClassTag[PuzzleNode] = classTag[PuzzleNode]

  object romaniaBestFirst extends BestFirstSearch[RomaniaState, RomaniaAction] {
    override implicit val nCT: ClassTag[RomaniaNode] = cnCTag
  }
  object romaniaGreedy extends GreedyBestFirstSearch[RomaniaState, RomaniaAction] {
    override implicit val nCT: ClassTag[RomaniaNode] = cnCTag
  }
  object romaniaAStar extends AStarSearch[RomaniaState, RomaniaAction] {
    override implicit val nCT: ClassTag[RomaniaNode] = cnCTag
  }
  object romaniaIDAStar extends IterativeDeepeningAStarSearch[RomaniaState, RomaniaAction] {
    override implicit val nCT: ClassTag[RomaniaNode] = cnCTag
  }
  object puzzleAStar extends AStarSearch[Vector[Int], Move] {
    override implicit val nCT: ClassTag[PuzzleNode] = puzzleTag
  }
  object puzzleIDAStar extends IterativeDeepeningAStarSearch[Vector[Int], Move] {
    override implicit val nCT: ClassTag[PuzzleNode] = puzzleTag
  }

  val aradToBucharest = new RomaniaRoadProblem(In(Arad), In(Bucharest))

  def name(state: RomaniaState): String = state match {
    case In(city) => city.name
  }

  val straightLine: RomaniaState => Double = {
    case In(city) => straightLineDistanceToBucharest(city)
  }

  val optimalRoute: List[RomaniaAction] = List(GoTo(Sibiu), GoTo(RimnicuVilcea), GoTo(Pitesti), GoTo(Bucharest))

  "best-first search" should {
    "expand the cities in alphabetical order with f = the name of the city" in {
      romaniaBestFirst
        .bestFirstSearch(aradToBucharest, (n: RomaniaNode) => name(n.state), NoAction)
        .map(romaniaBestFirst.solution) must beSome(List(GoTo(Sibiu), GoTo(Fagaras), GoTo(Bucharest)))
    }
    "expand the cities in the order of their reversed names with f = the reversed name" in {
      romaniaBestFirst
        .bestFirstSearch(
          aradToBucharest,
          (n: RomaniaNode) => name(n.state).reverse,
          NoAction
        )
        .map(romaniaBestFirst.solution) must beSome(
        List(
          GoTo(Timisoara),
          GoTo(Lugoj),
          GoTo(Mehadia),
          GoTo(Drobeta),
          GoTo(Craiova),
          GoTo(Pitesti),
          GoTo(Bucharest)
        )
      )
    }
  }

  "greedy best-first search with the straight-line distance must go through Fagaras" in {
    romaniaGreedy.search(aradToBucharest, straightLine, NoAction) must beSome(
      List(GoTo(Sibiu), GoTo(Fagaras), GoTo(Bucharest))
    )
    romaniaGreedy.treeSearch(aradToBucharest, straightLine, NoAction) must beSome(
      List(GoTo(Sibiu), GoTo(Fagaras), GoTo(Bucharest))
    )
  }

  "A* with the straight-line distance must find the optimal route, of cost 418" in {
    romaniaAStar.search(aradToBucharest, straightLine, NoAction) must beSome(optimalRoute)
    romaniaAStar.treeSearch(aradToBucharest, straightLine, NoAction) must beSome(optimalRoute)
    romaniaAStar.searchNode(aradToBucharest, straightLine, NoAction).map(_.cost) must beSome(418)
  }

  "IDA* with the straight-line distance must find the optimal route" in {
    romaniaIDAStar.search(aradToBucharest, straightLine, NoAction) must beSome(optimalRoute)
    romaniaIDAStar.searchNode(aradToBucharest, straightLine, NoAction).map(_.cost) must beSome(418)
  }

  "on the 8-puzzle" should {
    val puzzle = new EightPuzzleProblem(Vector(1, 2, 3, 4, 5, 7, 8, 6, 0))
    val easy   = new EightPuzzleProblem(Vector(1, 2, 3, 4, 5, 6, 0, 7, 8))

    def follow(problem: EightPuzzleProblem, moves: List[Move]): Vector[Int] =
      moves.foldLeft(problem.initialState)(problem.result)

    "A* with the misplaced tiles find a solution of 12 moves" in {
      val moves = puzzleAStar.search(puzzle, misplacedTiles(goal), NoMove)
      moves.map(_.size) must beSome(12)
      moves.map(follow(puzzle, _)) must beSome(goal)
    }
    "IDA* with the Manhattan distance find a solution of the same length" in {
      val moves = puzzleIDAStar.search(puzzle, manhattanDistance(goal), NoMove)
      moves.map(_.size) must beSome(12)
      moves.map(follow(puzzle, _)) must beSome(goal)
    }
    "A* and IDA* move the blank right twice when the goal is two moves away" in {
      puzzleAStar.search(easy, misplacedTiles(goal), NoMove) must beSome(List[Move](MoveRight, MoveRight))
      puzzleIDAStar.search(easy, misplacedTiles(goal), NoMove) must beSome(List[Move](MoveRight, MoveRight))
    }
  }

  // edge cases: the start is the goal, and the goal cannot be reached
  "the informed searches" should {
    val isolated = new RomaniaRoadProblem(In(Arad), In(Bucharest)) {
      override def actions(state: RomaniaState): List[RomaniaAction] = Nil
    }
    "return the empty plan when the start is the goal" in {
      val atGoal = new RomaniaRoadProblem(In(Bucharest), In(Bucharest))
      romaniaAStar.search(atGoal, straightLine, NoAction) must beSome(List.empty[RomaniaAction])
      romaniaGreedy.search(atGoal, straightLine, NoAction) must beSome(List.empty[RomaniaAction])
      romaniaIDAStar.search(atGoal, straightLine, NoAction) must beSome(List.empty[RomaniaAction])
    }
    "fail when the goal cannot be reached" in {
      romaniaAStar.search(isolated, straightLine, NoAction) must beNone
      romaniaGreedy.search(isolated, straightLine, NoAction) must beNone
      romaniaAStar.treeSearch(isolated, straightLine, NoAction) must beNone
      romaniaIDAStar.search(isolated, straightLine, NoAction) must beNone
    }
    "break ties of f in the order the nodes were added" in {
      // first in, first out among equal f: Sibiu, Timisoara and Zerind leave Arad in this order, and the route
      // through Fagaras reaches Bucharest first (the last-in, first-out order would go through Timisoara)
      romaniaBestFirst.bestFirstSearch(aradToBucharest, (_: RomaniaNode) => 0, NoAction)
        .map(romaniaBestFirst.solution) must beSome(List(GoTo(Sibiu), GoTo(Fagaras), GoTo(Bucharest)))
    }
  }
}
