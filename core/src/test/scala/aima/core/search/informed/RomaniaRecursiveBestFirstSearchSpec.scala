package aima.core.search.informed

import aima.core.search.HeuristicsNode
import aima.core.search.problems.Romania._
import org.specs2.mutable.Specification
import org.specs2.specification.Scope

import scala.reflect.{ClassTag, classTag}

class RomaniaRecursiveBestFirstSearchSpec extends Specification {

  // straight-line distances to Bucharest (figure 3.22, 3rd edition)
  val sld: Map[City, Double] = Map(
    Arad -> 366.0, Bucharest -> 0.0, Craiova -> 160.0, Drobeta -> 242.0, Eforie -> 161.0, Fagaras -> 176.0,
    Giurgiu -> 77.0, Hirsova -> 151.0, Iasi -> 226.0, Lugoj -> 244.0, Mehadia -> 241.0, Neamt -> 234.0,
    Oradea -> 380.0, Pitesti -> 100.0, RimnicuVilcea -> 193.0, Sibiu -> 253.0, Timisoara -> 329.0,
    Urziceni -> 80.0, Vaslui -> 199.0, Zerind -> 374.0
  )

  val hSLD: HeuristicsNode[RomaniaState, RomaniaAction] => Double = _.state match {
    case In(city) => sld(city)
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
}
