package aima.core.search.uninformed

import aima.core.search.{Problem, StateNode}
import org.specs2.mutable.Specification
import org.specs2.specification.Scope

import scala.reflect.{ClassTag, classTag}

/**
  * A tree where the first child of the root is cut off and the last one fails:
  * A -> {B, C}, B -> {D}, D -> {G}, and C has no actions; G is the goal, at depth 3.
  *
  * @author Donato Meoli
  */
class MixedChildrenDepthLimitedSearchSpec extends Specification {

  object TreeProblem extends Problem[String, String] {
    private val children = Map("A" -> List("B", "C"), "B" -> List("D"), "D" -> List("G"))
    def initialState: String                                  = "A"
    def isGoalState(state: String): Boolean                   = state == "G"
    def actions(state: String): List[String]                  = children.getOrElse(state, Nil)
    def result(state: String, action: String): String         = action
    def stepCost(state: String, action: String, s: String): Int = 1
  }

  val stringNodeTag: ClassTag[StateNode[String, String]] = classTag[StateNode[String, String]]

  trait context extends Scope {
    val dls = new DepthLimitedTreeSearch[String, String] {
      override implicit val nCT: ClassTag[StateNode[String, String]] = stringNodeTag
    }
    val ids = new IterativeDeepeningSearch[String, String] {
      val depthLimitedTreeSearch = dls
    }
  }

  "a cutoff below the first child and a failure below the last one" should {
    "give a cutoff, not a failure" in new context {
      dls.search(TreeProblem, 2, "") must beSuccessfulTry.like { case CutOff(_) => ok }
    }
  }

  "iterative deepening" should {
    "go past that depth and find the goal at depth 3" in new context {
      ids.search(TreeProblem, "") must beSuccessfulTry.like { case Solution("B" :: "D" :: "G" :: Nil) => ok }
    }
  }
}
