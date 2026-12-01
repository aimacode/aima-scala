package aima.core.search.problems

import aima.core.search.StateNode
import aima.core.search.problems.PourProblem._
import aima.core.search.uninformed.BreadthFirstSearch
import org.specs2.mutable.Specification

import scala.reflect.{ClassTag, classTag}

/**
 * @author Donato Meoli
 */
class PourProblemSpec extends Specification {

  // outside the search object, so that classTag does not find the implicit tags being defined
  val jugsNodeTag: ClassTag[StateNode[Vector[Int], PourAction]] = classTag[StateNode[Vector[Int], PourAction]]
  val jugsStateTag: ClassTag[Vector[Int]]                       = classTag[Vector[Int]]
  val pourActionTag: ClassTag[PourAction]                       = classTag[PourAction]

  object jugsSearch extends BreadthFirstSearch[Vector[Int], PourAction] {
    override implicit val sCT: ClassTag[Vector[Int]]                     = jugsStateTag
    override implicit val aCT: ClassTag[PourAction]                      = pourActionTag
    override implicit val nCT: ClassTag[StateNode[Vector[Int], PourAction]] = jugsNodeTag
  }

  val jugs = new WaterJugsProblem(Vector(0, 0), Set(4), Vector(3, 5))

  "a jug must be filled, dumped, or poured into another until one is empty or the other full" in {
    (jugs.actions(Vector(0, 0)) must_== List(Fill(0), Fill(1), Pour(0, 1), Pour(1, 0))) and
      (jugs.result(Vector(0, 5), Pour(1, 0)) must_== Vector(3, 2)) and
      (jugs.result(Vector(2, 0), Pour(0, 1)) must_== Vector(0, 2)) and
      (jugs.result(Vector(3, 2), Dump(0)) must_== Vector(0, 2)) and
      (jugs.isGoalState(Vector(3, 4)) must beTrue)
  }

  "breadth-first search must return the empty plan when a jug already holds the amount" in {
    jugsSearch.search(new WaterJugsProblem(Vector(2, 0), Set(2), Vector(3, 5)), NoPour) must beSome(List.empty[PourAction])
  }

  "breadth-first search must fail on an odd amount with jugs of 2 and 4, whose levels are all even" in {
    jugsSearch.search(new WaterJugsProblem(Vector(0, 0), Set(3), Vector(2, 4)), NoPour) must beNone
  }

  "breadth-first search must measure 4 with the jugs of 3 and 5 in the fewest steps, 6" in {
    val solution = jugsSearch.search(jugs, NoPour)
    val end      = solution.map(_.foldLeft(jugs.initialState)(jugs.result))
    (solution.map(_.size) must_== Some(6)) and (end.exists(_.contains(4)) must beTrue)
  }
}
