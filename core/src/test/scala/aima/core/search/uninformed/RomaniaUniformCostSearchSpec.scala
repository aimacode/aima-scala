package aima.core.search.uninformed

import aima.core.search.{CostNode, Problem}
import aima.core.search.problems.Romania._
import org.specs2.mutable.Specification
import org.specs2.specification.Scope

import scala.reflect.{ClassTag, classTag}

/**
  * @author Donato Meoli
  * @author Shawn Garner
  */
class RomaniaUniformCostSearchSpec extends Specification {

  // outside the search object, so that classTag does not find the implicit tag being defined
  val diamondTag: ClassTag[CostNode[String, String]] = classTag[CostNode[String, String]]

  "going from Arad to Arad must return no actions" in new context {
    search(new RomaniaRoadProblem(In(Arad), In(Arad)), NoAction) must beSome(List.empty[RomaniaAction])
  }

  "going from Arad to Bucharest must return a list of actions" in new context {
    search(new RomaniaRoadProblem(In(Arad), In(Bucharest)), NoAction) must_== Some(List(
      GoTo(Sibiu),
      GoTo(RimnicuVilcea),
      GoTo(Pitesti),
      GoTo(Bucharest)
    ))
  }

  trait context extends Scope with UniformCostSearch[RomaniaState, RomaniaAction] {
    override implicit val nCT: ClassTag[CostNode[RomaniaState, RomaniaAction]] = cnCTag
  }

  "a city without roads out of it must fail" in new context {
    val isolated = new RomaniaRoadProblem(In(Arad), In(Bucharest)) {
      override def actions(state: RomaniaState): List[RomaniaAction] = Nil
    }
    search(isolated, NoAction) must beNone
  }

  // S reaches G through A or through B at the same cost 2, and directly at cost 3
  final class Diamond extends Problem[String, String] {
    private val edges: Map[String, List[(String, Int)]] =
      Map("S" -> List("A" -> 1, "B" -> 1, "G" -> 3), "A" -> List("G" -> 1), "B" -> List("G" -> 1), "G" -> Nil)
    def initialState: String                                   = "S"
    def isGoalState(state: String): Boolean                    = state == "G"
    def actions(state: String): List[String]                   = edges(state).map(_._1)
    def result(state: String, action: String): String          = action
    def stepCost(state: String, action: String, next: String): Int = edges(state).toMap.apply(next)
  }

  object diamondSearch extends UniformCostSearch[String, String] {
    override implicit val nCT: ClassTag[CostNode[String, String]] = diamondTag
  }

  "two paths of the same cost must give one of them, never the costlier direct road" in {
    List[Option[List[String]]](Some(List("A", "G")), Some(List("B", "G"))) must contain(diamondSearch.search(new Diamond, ""))
  }
}
