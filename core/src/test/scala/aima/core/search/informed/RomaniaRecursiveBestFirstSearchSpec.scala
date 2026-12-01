package aima.core.search.informed

import aima.core.search.HeuristicsNode
import aima.core.search.problems.Romania._
import org.specs2.mutable.Specification
import org.specs2.specification.Scope

import scala.reflect.{ClassTag, classTag}

/**
 * @author Donato Meoli
 */
class RomaniaRecursiveBestFirstSearchSpec extends Specification {

  val hSLD: HeuristicsNode[RomaniaState, RomaniaAction] => Double = _.state match {
    case In(city) => straightLineDistanceToBucharest(city)
  }

  val nodeTag: ClassTag[HeuristicsNode[RomaniaState, RomaniaAction]] =
    classTag[HeuristicsNode[RomaniaState, RomaniaAction]]
  val stateTag: ClassTag[RomaniaState]   = classTag[RomaniaState]
  val actionTag: ClassTag[RomaniaAction] = classTag[RomaniaAction]

  trait context extends Scope with RecursiveBestFirstSearch[RomaniaState, RomaniaAction] {
    override implicit val nCT: ClassTag[HeuristicsNode[RomaniaState, RomaniaAction]] = nodeTag
    override implicit val sCT: ClassTag[RomaniaState]                              = stateTag
    override implicit val aCT: ClassTag[RomaniaAction]                             = actionTag
  }

  "going from Arad to Arad must return no actions" in new context {
    search(new RomaniaRoadProblem(In(Arad), In(Arad)), NoAction, hSLD) must_== Solution(Nil)
  }

  "going from Arad to Bucharest must find the optimal route, as A* does (figure 3.27)" in new context {
    search(new RomaniaRoadProblem(In(Arad), In(Bucharest)), NoAction, hSLD) must_==
      Solution(List(GoTo(Sibiu), GoTo(RimnicuVilcea), GoTo(Pitesti), GoTo(Bucharest)))
  }

  "a city without roads out of it must fail with an infinite f-limit" in new context {
    val isolated = new RomaniaRoadProblem(In(Arad), In(Bucharest)) {
      override def actions(state: RomaniaState): List[RomaniaAction] = Nil
    }
    search(isolated, NoAction, hSLD) must_== SearchFailure(Double.PositiveInfinity)
  }
}
