package aima.core.search.uninformed

import aima.core.search.{Problem, StateNode}
import org.specs2.mutable.Specification

import scala.reflect.{ClassTag, classTag}

/**
 * TREE-SEARCH and GRAPH-SEARCH of figure 3.7 (3rd edition), each with a FIFO frontier.
 *
 * @author Donato Meoli
 */
class TreeGraphSearchSpec extends Specification {

  // from a number below 20, add one or double it
  final class Arithmetic(start: Int, goal: Int) extends Problem[Int, String] {
    def initialState: Int                                  = start
    def isGoalState(state: Int): Boolean                   = state == goal
    def actions(state: Int): List[String]                  = if (state < 20) List("+1", "*2") else Nil
    def result(state: Int, action: String): Int            = if (action == "+1") state + 1 else state * 2
    def stepCost(state: Int, action: String, next: Int): Int = 1
  }

  // outside the search objects, so that classTag does not find the implicit tags being defined
  val nodeTag: ClassTag[StateNode[Int, String]] = classTag[StateNode[Int, String]]
  val intTag: ClassTag[Int]                     = classTag[Int]
  val stringTag: ClassTag[String]               = classTag[String]

  object treeSearch extends TreeSearch[Int, String] {
    implicit val nCT: ClassTag[StateNode[Int, String]] = nodeTag
    def newFrontier(state: Int, noAction: String) =
      new FIFOQueueFrontier[Int, String, Node](StateNode(state, noAction, None))
    def newChildNode(problem: Problem[Int, String], parent: Node, action: String): Node =
      StateNode(problem.result(parent.state, action), action, Some(parent))
  }

  object graphSearch extends GraphSearch[Int, String] {
    implicit val sCT: ClassTag[Int]                     = intTag
    implicit val aCT: ClassTag[String]                  = stringTag
    implicit val nCT: ClassTag[StateNode[Int, String]] = nodeTag
    def newFrontier(state: Int, noAction: String) =
      new FIFOQueueFrontier[Int, String, Node](StateNode(state, noAction, None))
  }

  "Tree search" should {
    "find the shortest sequence of actions with a FIFO frontier" in {
      treeSearch.search(new Arithmetic(1, 10), "") must_== Some(List("+1", "*2", "+1", "*2"))
    }
    "return the empty plan when the initial state is a goal" in {
      treeSearch.search(new Arithmetic(5, 5), "") must_== Some(Nil)
    }
  }

  "Graph search" should {
    "find the same shortest sequence of actions" in {
      (graphSearch.search(new Arithmetic(1, 10), "") must_== Some(List("+1", "*2", "+1", "*2"))) and
        (graphSearch.search(new Arithmetic(3, 7), "") must_== Some(List("*2", "+1")))
    }
    "return the empty plan when the initial state is a goal" in {
      graphSearch.search(new Arithmetic(5, 5), "") must_== Some(Nil)
    }
    "report failure once every reachable state is explored" in {
      graphSearch.search(new Arithmetic(1, -1), "") must_== None
    }
  }
}
