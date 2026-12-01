package aima.core.search.uninformed

import aima.core.search.StateNode
import aima.core.search.problems.NQueensProblem
import aima.core.search.problems.Romania._
import org.specs2.mutable.Specification

import scala.reflect.{ClassTag, classTag}

/**
 * @author Donato Meoli
 */
class DepthFirstSearchSpec extends Specification {

  // outside the object, so that classTag does not find the implicit nCT being defined
  val queensNodeTag: ClassTag[StateNode[Vector[Int], Int]] = classTag[StateNode[Vector[Int], Int]]

  object queensSearch extends DepthFirstTreeSearch[Vector[Int], Int] {
    override implicit val nCT: ClassTag[StateNode[Vector[Int], Int]] = queensNodeTag
  }

  object romaniaSearch extends DepthFirstGraphSearch[RomaniaState, RomaniaAction] {
    override implicit val sCT: ClassTag[RomaniaState]                     = sCTag
    override implicit val aCT: ClassTag[RomaniaAction]                    = aCTag
    override implicit val nCT: ClassTag[StateNode[RomaniaState, RomaniaAction]] = snCTag
  }

  "depth-first tree search must place the 8 queens trying the last row first" in {
    val problem = new NQueensProblem(8)
    queensSearch.search(problem, problem.noAction) must beSome(List(7, 3, 0, 2, 5, 1, 6, 4))
  }

  "depth-first graph search must go from Arad to Bucharest along the last road of each city" in {
    romaniaSearch.search(new RomaniaRoadProblem(In(Arad), In(Bucharest)), NoAction) must beSome(
      List(
        GoTo(Timisoara),
        GoTo(Lugoj),
        GoTo(Mehadia),
        GoTo(Drobeta),
        GoTo(Craiova),
        GoTo(Pitesti),
        GoTo(Bucharest)
      )
    )
  }

  "depth-first tree search must place a single queen at once and find no placement of 3 queens" in {
    val one   = new NQueensProblem(1)
    val three = new NQueensProblem(3)
    (queensSearch.search(one, one.noAction) must beSome(List(0))) and
      (queensSearch.search(three, three.noAction) must beNone)
  }

  "depth-first graph search must fail when no road leaves Arad" in {
    val isolated = new RomaniaRoadProblem(In(Arad), In(Bucharest)) {
      override def actions(state: RomaniaState): List[RomaniaAction] = Nil
    }
    romaniaSearch.search(isolated, NoAction) must beNone
  }

  "depth-first graph search from Arad to Arad must return no actions" in {
    romaniaSearch.search(new RomaniaRoadProblem(In(Arad), In(Arad)), NoAction) must beSome(List.empty[RomaniaAction])
  }
}
