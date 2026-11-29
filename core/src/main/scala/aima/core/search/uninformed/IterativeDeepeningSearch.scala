package aima.core.search.uninformed

import aima.core.search.Problem

import scala.annotation.tailrec
import scala.util.{Failure, Success, Try}

/**
  * <pre>
  * function ITERATIVE-DEEPENING-SEARCH(problem) returns a solution, or failure
  *   for depth = 0 to &infin; do
  *     result &larr; DEPTH-LIMITED-SEARCH(problem, depth)
  *     if result &ne; cutoff then return result
  * </pre>
  *
  * Figure 3.18 (3rd edition; 3.12 in the 4th edition).
  *
  * @author Shawn Garner
  */
trait IterativeDeepeningSearch[State, Action] {
  def depthLimitedTreeSearch: DepthLimitedTreeSearch[State, Action]

  def search(problem: Problem[State, Action], noAction: Action): Try[DLSResult[Action]] = {
    @tailrec def searchHelper(currentDepth: Int): Try[DLSResult[Action]] = {
      val result = depthLimitedTreeSearch.search(problem, currentDepth, noAction)

      result match {
        case Success(Solution(_)) | Failure(_) => result
        case _ if currentDepth == Int.MaxValue =>
          Failure[DLSResult[Action]](new Exception("Depth has reached Int.MaxValue"))
        case _ => searchHelper(currentDepth + 1)
      }
    }

    searchHelper(currentDepth = 0)
  }
}
