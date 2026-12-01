package aima.core.search.problems

import org.specs2.mutable.Specification
import Romania._

/**
  * @author Shawn Garner
  * @author Donato Meoli
  */
class RomaniaRoadMapSpec extends Specification {

  "Arad name" in {
    Arad.name must_== "Arad"
  }

  "Arad Connections" in {
    roadsFromCity.getOrElse(Arad, List.empty[Road]).map(_.to) must_== List(Sibiu, Timisoara, Zerind)
  }

  "Bucharest Connections" in {
    roadsFromCity.getOrElse(Bucharest, List.empty[Road]).map(_.to) must_== List(Giurgiu, Urziceni, Fagaras, Pitesti)
  }

  "the road problem must drive along the roads of figure 3.2 at their cost" in {
    val problem = new RomaniaRoadProblem(In(Arad), In(Bucharest))
    (problem.actions(In(Arad)) must_== List(GoTo(Sibiu), GoTo(Timisoara), GoTo(Zerind))) and
      (problem.result(In(Arad), GoTo(Sibiu)) must_== In(Sibiu)) and
      (problem.stepCost(In(Arad), GoTo(Sibiu), In(Sibiu)) must_== 140) and
      (problem.stepCost(In(Pitesti), GoTo(Bucharest), In(Bucharest)) must_== 101) and
      (problem.isGoalState(In(Bucharest)) must beTrue) and
      (problem.isGoalState(In(Arad)) must beFalse) and
      (straightLineDistanceToBucharest(Arad) must_== 366.0)
  }
}
