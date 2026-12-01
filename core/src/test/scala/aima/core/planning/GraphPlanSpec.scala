package aima.core.planning

import aima.core.logic.fol.Constant
import org.specs2.mutable.Specification

/**
  * The planning graph of section 10.3 and GRAPHPLAN (figure 10.9), ported from aima-python's test_planning.py and
  * test_graphplan.py.
  *
  * @author Donato Meoli
  */
class GraphPlanSpec extends Specification {
  import PlanningProblems._

  private val cake      = Constant("Cake")
  private val haveCake  = Literal(atom("Have", cake))
  private val eatenCake = Literal(atom("Eaten", cake))

  private def mutexPair(l1: Literal, l2: Literal): Set[Literal] = Set(l1, l2)

  private def levels(problem: PlanningProblem): Option[List[Set[String]]] =
    GraphPlan(problem).map(_.map(_.map(_.toString).toSet))

  "the planning graph" should {
    "grow by one level at each expansion" in {
      val graph = PlanningGraph(spareTire)
      (graph.numLevels, graph.expand.numLevels, graph.expand.expand.numLevels) must_== ((1, 2, 3))
    }
    "hold the initial state, with a negative literal for each fluent that does not hold, at level 0" in {
      PlanningGraph(haveCakeAndEatCakeToo).literals(0) must_== Set(haveCake, !eatenCake)
    }
    "be the planning graph of figure 10.8 for the cake problem" in {
      val graph = PlanningGraph(haveCakeAndEatCakeToo).expand.expand
      val eat   = graph.actions(0).collectFirst { case a: GraphAction => a }.get
      (
        graph.literals(1),
        graph.literalMutexes(1),
        graph.literalMutexes(2),
        graph.actionMutexes(0).filter(_.contains(eat))
      ) must_== ((
        Set(haveCake, !haveCake, eatenCake, !eatenCake),
        Set(
          mutexPair(haveCake, !haveCake),
          mutexPair(eatenCake, !eatenCake),
          mutexPair(haveCake, eatenCake),
          mutexPair(!haveCake, !eatenCake)
        ),
        Set(mutexPair(haveCake, !haveCake), mutexPair(eatenCake, !eatenCake), mutexPair(!haveCake, !eatenCake)),
        Set(Set[GraphStep](eat, Persistence(haveCake)), Set[GraphStep](eat, Persistence(!eatenCake)))
      ))
    }
    "level off when nothing changes" in {
      val graph = PlanningGraph(haveCakeAndEatCakeToo).expand.expand
      (graph.leveledOff, graph.expand.leveledOff) must_== ((false, true))
    }
  }

  "GRAPHPLAN" should {
    "remove both tires, then put on the spare" in {
      levels(spareTire) must beSome(List(Set("Remove(Flat, Axle)", "Remove(Spare, Trunk)"), Set("PutOn(Spare, Axle)")))
    }
    "eat the cake, then bake one" in {
      levels(haveCakeAndEatCakeToo) must beSome(List(Set("Eat(Cake)"), Set("Bake(Cake)")))
    }
    "load, fly and unload both planes in parallel" in {
      levels(airCargo) must beSome(
        List(
          Set("Load(C1, P1, SFO)", "Load(C2, P2, JFK)"),
          Set("Fly(P1, SFO, JFK)", "Fly(P2, JFK, SFO)"),
          Set("Unload(C1, P1, JFK)", "Unload(C2, P2, SFO)")
        )
      )
    }
    "solve the Sussman anomaly" in {
      levels(blocksWorld) must beSome(
        List(Set("MoveToTable(C, A)"), Set("Move(B, Table, C)"), Set("Move(A, Table, B)"))
      )
    }
    "solve the simple blocks world" in {
      levels(simpleBlocksWorld) must beSome(
        List(Set("ToTable(A, B)"), Set("FromTable(B, A)"), Set("FromTable(C, B)"))
      )
    }
    "put on both socks, then both shoes" in {
      levels(socksAndShoes) must beSome(List(Set("LeftSock", "RightSock"), Set("LeftShoe", "RightShoe")))
    }
    "visit both stores in the shopping problem" in {
      val plan   = GraphPlan.plan(shopping)
      val bought = plan.toList.flatten.map(_.toString).filter(_.startsWith("Buy")).toSet
      (plan.map(shopping.isSolution), bought) must_==
        ((Some(true), Set("Buy(Milk, SM)", "Buy(Banana, SM)", "Buy(Drill, HW)")))
    }
    "give total-order plans that solve the problems" in {
      val problems =
        List(spareTire, haveCakeAndEatCakeToo, airCargo, blocksWorld, simpleBlocksWorld, shopping, socksAndShoes)
      problems.map(p => GraphPlan.plan(p).map(p.isSolution)) must_== problems.map(_ => Some(true))
    }
    "fail when the graph and the nogoods level off, as for the cake problem without Bake" in {
      val noBake = haveCakeAndEatCakeToo.copy(actions = haveCakeAndEatCakeToo.actions.filter(_.name == "Eat"))
      GraphPlan(noBake) must beNone
    }
  }

  "Linearize" should {
    def ground(problem: PlanningProblem, name: String): Action = problem.groundActions.find(_.toString == name).get

    "order the actions of a level so that each is applicable in turn" in {
      val (shoe, sock) = (ground(socksAndShoes, "RightShoe"), ground(socksAndShoes, "RightSock"))
      GraphPlan.linearize(socksAndShoes, List(List(shoe, sock))) must_== Some(List(sock, shoe))
    }
    "execute the levels in turn" in {
      val (leftSock, rightSock) = (ground(socksAndShoes, "LeftSock"), ground(socksAndShoes, "RightSock"))
      val (leftShoe, rightShoe) = (ground(socksAndShoes, "LeftShoe"), ground(socksAndShoes, "RightShoe"))
      GraphPlan.linearize(socksAndShoes, List(List(leftSock, rightSock), List(rightShoe, leftShoe))) must_==
        Some(List(leftSock, rightSock, rightShoe, leftShoe))
    }
    "fail when no order of a level is applicable" in {
      GraphPlan.linearize(socksAndShoes, List(List(ground(socksAndShoes, "RightShoe")))) must_== None
    }
    "give the plan of figure 10.3 from the levels of GRAPHPLAN on the three-block tower" in {
      GraphPlan(threeBlockTower).flatMap(GraphPlan.linearize(threeBlockTower, _)).map(_.map(_.toString)) must_==
        Some(List("MoveToTable(C, A)", "Move(B, Table, C)", "Move(A, Table, B)"))
    }
  }

  "the edge cases of GRAPHPLAN" should {
    "return an empty plan when the goal holds in the initial state" in {
      val solved = threeBlockTower.copy(goal = List(pos("On", Constant("C"), Constant("A"))))
      GraphPlan(solved).map(_.flatten) must beSome(List.empty[Action])
    }
    "fail when the graph levels off without the goal" in {
      val impossible = threeBlockTower.copy(goal = List(pos("On", Constant("A"), Constant("A"))))
      GraphPlan(impossible) must beNone
    }
  }
}
