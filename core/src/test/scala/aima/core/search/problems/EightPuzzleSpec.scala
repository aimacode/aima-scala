package aima.core.search.problems

import aima.core.search.problems.EightPuzzle._
import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class EightPuzzleSpec extends Specification {

  val puzzle = new EightPuzzleProblem(Vector(1, 2, 3, 4, 5, 7, 8, 6, 0))

  "the blank must move only inside the board" in {
    puzzle.actions(Vector(0, 1, 2, 3, 4, 5, 6, 7, 8)) must beEqualTo(List(MoveDown, MoveRight))
    puzzle.actions(Vector(6, 3, 5, 1, 8, 4, 2, 0, 7)) must beEqualTo(List(MoveUp, MoveLeft, MoveRight))
    puzzle.actions(Vector(4, 8, 1, 6, 0, 2, 3, 5, 7)) must beEqualTo(List(MoveUp, MoveDown, MoveLeft, MoveRight))
    puzzle.actions(Vector(1, 2, 3, 4, 5, 6, 7, 8, 0)) must beEqualTo(List(MoveUp, MoveLeft))
  }

  "a move must swap the blank with the tile it moves to" in {
    puzzle.result(Vector(0, 1, 2, 3, 4, 5, 6, 7, 8), MoveDown) must beEqualTo(Vector(3, 1, 2, 0, 4, 5, 6, 7, 8))
    puzzle.result(Vector(6, 3, 5, 1, 8, 4, 2, 0, 7), MoveLeft) must beEqualTo(Vector(6, 3, 5, 1, 8, 4, 0, 2, 7))
    puzzle.result(Vector(3, 4, 1, 7, 6, 0, 2, 8, 5), MoveUp) must beEqualTo(Vector(3, 4, 0, 7, 6, 1, 2, 8, 5))
    puzzle.result(Vector(1, 8, 4, 7, 2, 6, 3, 0, 5), MoveRight) must beEqualTo(Vector(1, 8, 4, 7, 2, 6, 3, 5, 0))
  }

  "the goal test and the solvability must be those of aima-python" in {
    puzzle.isGoalState(Vector(1, 2, 3, 4, 5, 6, 7, 8, 0)) must beTrue
    puzzle.isGoalState(Vector(0, 1, 2, 3, 4, 5, 6, 7, 8)) must beFalse
    isSolvable(Vector(6, 3, 5, 1, 8, 4, 2, 0, 7)) must beTrue
    isSolvable(Vector(1, 2, 3, 4, 5, 6, 8, 7, 0)) must beFalse
    isSolvable(Vector(7, 0, 2, 8, 5, 3, 6, 4, 1)) must beFalse
  }

  "the heuristics must count the misplaced tiles and their Manhattan distances" in {
    misplacedTiles(goal)(Vector(1, 2, 3, 4, 5, 6, 0, 7, 8)) must beEqualTo(2.0)
    manhattanDistance(goal)(Vector(1, 2, 3, 4, 5, 6, 0, 7, 8)) must beEqualTo(2.0)
    manhattanDistance(goal)(Vector(8, 1, 2, 3, 4, 5, 6, 7, 0)) must beEqualTo(14.0)
  }

  "the goal must be solvable and have heuristics 0, and two swapped tiles must be unsolvable" in {
    isSolvable(goal) must beTrue
    misplacedTiles(goal)(goal) must beEqualTo(0.0)
    manhattanDistance(goal)(goal) must beEqualTo(0.0)
    isSolvable(Vector(2, 1, 3, 4, 5, 6, 7, 8, 0)) must beFalse
    new EightPuzzleProblem(goal).isGoalState(goal) must beTrue
  }
}
