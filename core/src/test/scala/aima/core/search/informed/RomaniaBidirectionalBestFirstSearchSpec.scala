package aima.core.search.informed

import aima.core.search.CostNode
import aima.core.search.problems.Romania._
import aima.core.search.uninformed.UniformCostSearch
import org.specs2.mutable.Specification
import org.specs2.specification.Scope

import scala.reflect.ClassTag

/**
 * @author Donato Meoli
 */
class RomaniaBidirectionalBestFirstSearchSpec extends Specification {

  object ucs extends UniformCostSearch[RomaniaState, RomaniaAction] {
    override implicit val nCT: ClassTag[CostNode[RomaniaState, RomaniaAction]] = cnCTag
  }

  val pathCost: CostNode[RomaniaState, RomaniaAction] => Double = _.cost.toDouble

  val pathCostPlusSLD: CostNode[RomaniaState, RomaniaAction] => Double = node =>
    node.state match {
      case In(city) => node.cost + straightLineDistanceToBucharest(city)
    }

  /** The state reached by the actions from the initial state of the problem, and the cost of the path. */
  def follow(problem: RomaniaRoadProblem, actions: List[RomaniaAction]): (RomaniaState, Int) =
    actions.foldLeft((problem.initialState, 0)) {
      case ((state, cost), action) =>
        val next = problem.result(state, action)
        (next, cost + problem.stepCost(state, action, next))
    }

  trait context extends Scope with BidirectionalBestFirstSearch[RomaniaState, RomaniaAction] {
    override implicit val nCT: ClassTag[CostNode[RomaniaState, RomaniaAction]] = cnCTag

    def bibf(from: City, to: City, fF: EvaluationFunction): Option[List[RomaniaAction]] =
      search(new RomaniaRoadProblem(In(from), In(to)), fF, new RomaniaRoadProblem(In(to), In(from)), pathCost, NoAction)
  }

  "going from Arad to Arad must return no actions" in new context {
    bibf(Arad, Arad, pathCost) must beSome(List.empty[RomaniaAction])
  }

  "with no road at all, no route must be found" in new context {
    class Isolated(from: City, to: City) extends RomaniaRoadProblem(In(from), In(to)) {
      override def actions(state: RomaniaState): List[RomaniaAction] = Nil
    }
    search(new Isolated(Arad, Bucharest), pathCost, new Isolated(Bucharest, Arad), pathCost, NoAction) must beNone
  }

  "going from Arad to Bucharest must find the optimal route" in new context {
    bibf(Arad, Bucharest, pathCost) must beSome(List(GoTo(Sibiu), GoTo(RimnicuVilcea), GoTo(Pitesti), GoTo(Bucharest)))
  }

  "going from Arad to Bucharest with the straight-line distance on the forward frontier must find the same route" in
    new context {
      bibf(Arad, Bucharest, pathCostPlusSLD) must beSome(
        List(GoTo(Sibiu), GoTo(RimnicuVilcea), GoTo(Pitesti), GoTo(Bucharest))
      )
    }

  "the routes must reach the goal at the cost of uniform-cost search" in new context {
    val pairs = List(Arad -> Bucharest, Arad -> Eforie, Neamt -> Timisoara, Oradea -> Giurgiu, Lugoj -> Iasi)
    val costs = pairs.map {
      case (from, to) =>
        val problem = new RomaniaRoadProblem(In(from), In(to))
        (bibf(from, to, pathCost).map(follow(problem, _)), ucs.search(problem, NoAction).map(follow(problem, _)))
    }
    costs.map(_._1) must beEqualTo(costs.map(_._2))
    costs.map(_._1.map(_._1)) must beEqualTo(pairs.map(pair => Option[RomaniaState](In(pair._2))))
  }
}
