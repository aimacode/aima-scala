package aima.core.search

import aima.core.search.informed.BestFirstSearch
import aima.core.search.problems.Romania._
import aima.core.search.uninformed.BreadthFirstSearch
import org.specs2.mutable.Specification

import scala.reflect.ClassTag

/**
 * @author Donato Meoli
 */
class SearchNodeSpec extends Specification {

  object costSearch extends BestFirstSearch[RomaniaState, RomaniaAction] {
    override implicit val nCT: ClassTag[CostNode[RomaniaState, RomaniaAction]] = cnCTag
  }

  object stateSearch extends BreadthFirstSearch[RomaniaState, RomaniaAction] {
    override implicit val sCT: ClassTag[RomaniaState]                           = sCTag
    override implicit val aCT: ClassTag[RomaniaAction]                          = aCTag
    override implicit val nCT: ClassTag[StateNode[RomaniaState, RomaniaAction]] = snCTag
  }

  val aradToBucharest = new RomaniaRoadProblem(In(Arad), In(Bucharest))

  "a child node must have the state of the action, its parent and the path cost added up" in {
    val root    = CostNode[RomaniaState, RomaniaAction](In(Arad), 0, NoAction, None)
    val sibiu   = costSearch.newChildNode(aradToBucharest, root, GoTo(Sibiu))
    val rimnicu = costSearch.newChildNode(aradToBucharest, sibiu, GoTo(RimnicuVilcea))
    (sibiu.state must_== In(Sibiu)) and
      (sibiu.cost must_== 140) and
      (rimnicu.cost must_== 220) and
      (rimnicu.parent must_== Some(sibiu)) and
      (costSearch.solution(rimnicu) must_== List(GoTo(Sibiu), GoTo(RimnicuVilcea))) and
      (costSearch.solution(root) must_== Nil)
  }

  "the solution of a state node must follow the parents back to the root" in {
    val root    = StateNode[RomaniaState, RomaniaAction](In(Arad), NoAction, None)
    val zerind  = stateSearch.newChildNode(aradToBucharest, root, GoTo(Zerind))
    val oradea  = stateSearch.newChildNode(aradToBucharest, zerind, GoTo(Oradea))
    val node: SearchNode[RomaniaState, RomaniaAction] = oradea
    (node.state must_== In(Oradea)) and
      (node.action must_== GoTo(Oradea)) and
      (node.parent.map(_.state) must_== Some(In(Zerind))) and
      (stateSearch.solution(oradea) must_== List(GoTo(Zerind), GoTo(Oradea)))
  }
}
