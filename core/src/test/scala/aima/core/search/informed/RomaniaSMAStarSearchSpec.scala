package aima.core.search.informed

import aima.core.search.HeuristicsNode
import aima.core.search.problems.Romania._
import org.specs2.mutable.Specification
import org.specs2.specification.Scope

import scala.reflect.{ClassTag, classTag}

/**
 * @author Donato Meoli
 */
class RomaniaSMAStarSearchSpec extends Specification {

  val hSLD: HeuristicsNode[RomaniaState, RomaniaAction] => Double = _.state match {
    case In(city) => straightLineDistanceToBucharest(city)
  }

  val nodeTag: ClassTag[HeuristicsNode[RomaniaState, RomaniaAction]] =
    classTag[HeuristicsNode[RomaniaState, RomaniaAction]]

  trait context extends Scope with SMAStarSearch[RomaniaState, RomaniaAction] {
    override implicit val nCT: ClassTag[HeuristicsNode[RomaniaState, RomaniaAction]] = nodeTag

    def sma(from: City, memory: Int): Option[List[RomaniaAction]] =
      search(new RomaniaRoadProblem(In(from), In(Bucharest)), NoAction, hSLD, memory)
  }

  val optimal = List(GoTo(Sibiu), GoTo(RimnicuVilcea), GoTo(Pitesti), GoTo(Bucharest))

  "going from Bucharest to Bucharest must return no actions" in new context {
    sma(Bucharest, 10) must beSome(List.empty[RomaniaAction])
  }

  "with enough memory, going from Arad to Bucharest must find the route of A* (cost 418)" in new context {
    sma(Arad, 100) must beSome(optimal)
  }

  "with 5 nodes, as many as on the optimal path, it must still find the optimal route" in new context {
    sma(Arad, 8) must beSome(optimal)
    sma(Arad, 5) must beSome(optimal)
  }

  "with 4 nodes, it must find the route through Fagaras (cost 450), the best one that fits" in new context {
    sma(Arad, 4) must beSome(List(GoTo(Sibiu), GoTo(Fagaras), GoTo(Bucharest)))
  }

  "with no road out of Arad, no route exists" in new context {
    val isolated = new RomaniaRoadProblem(In(Arad), In(Bucharest)) {
      override def actions(state: RomaniaState): List[RomaniaAction] = Nil
    }
    search(isolated, NoAction, hSLD, 100) must beNone
  }

  "with 3 nodes, no route fits in memory" in new context {
    sma(Arad, 3) must beNone
  }
}
