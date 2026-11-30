package aima.core.planning

import aima.core.logic.fol.Constant
import org.specs2.mutable.Specification

/**
  * The "have cake and eat cake too" problem (figure 10.7) and the other sample problems of aima-python's planning
  * tests, executed step by step and solved by SATPLAN.
  *
  * @author Donato Meoli
  */
class PlanningProblemsSpec extends Specification {
  import PlanningProblems._

  /** The ground actions of the problem named as in the plan, in the order of the plan. */
  private def actions(problem: PlanningProblem, plan: String*): List[Action] =
    plan.toList.map(name => problem.groundActions.find(_.toString == name).get)

  "the have cake and eat cake too problem" should {
    "not hold its goal in the initial state" in {
      haveCakeAndEatCakeToo.isGoal(haveCakeAndEatCakeToo.initial) must beFalse
    }
    "be solved by eating the cake and baking another one" in {
      haveCakeAndEatCakeToo.isSolution(actions(haveCakeAndEatCakeToo, "Eat(Cake)", "Bake(Cake)")) must beTrue
    }
    "not be solved by eating the cake only" in {
      haveCakeAndEatCakeToo.isSolution(actions(haveCakeAndEatCakeToo, "Eat(Cake)")) must beFalse
    }
    "be solved by SATPLAN in two steps" in {
      SATPlan(haveCakeAndEatCakeToo, 2).map(_.map(_.toString)) must beSome(List("Eat(Cake)", "Bake(Cake)"))
    }
  }

  "the three-block tower (the Sussman anomaly)" should {
    "not hold its goal in the initial state" in {
      threeBlockTower.isGoal(threeBlockTower.initial) must beFalse
    }
    "be solved by the plan of figure 10.3" in {
      threeBlockTower.isSolution(
        actions(threeBlockTower, "MoveToTable(C, A)", "Move(B, Table, C)", "Move(A, Table, B)")
      ) must beTrue
    }
    "not be solved by stacking B on C first" in {
      threeBlockTower.isSolution(actions(threeBlockTower, "Move(B, Table, C)", "Move(A, Table, B)")) must beFalse
    }
    "be solved by SATPLAN with the same plan" in {
      SATPlan(threeBlockTower, 3).map(_.map(_.toString)) must_==
        Some(List("MoveToTable(C, A)", "Move(B, Table, C)", "Move(A, Table, B)"))
    }
    "be one of the blocks worlds of blocksWorldOf, whose blocks are typed by Block" in {
      val (blockA, blockB) = (Constant("A"), Constant("B"))
      val twoBlocks = blocksWorldOf(
        Set(atom("On", blockA, blockB), atom("On", blockB, Constant("Table")), atom("Clear", blockA)),
        List(pos("On", blockB, blockA)),
        List(blockA, blockB)
      )
      (twoBlocks.initial.contains(atom("Block", blockB)), SATPlan(twoBlocks, 3).map(_.map(_.toString))) must_==
        ((true, Some(List("MoveToTable(A, B)", "Move(B, Table, A)"))))
    }
  }

  "the simple blocks world" should {
    "be solved by moving A to the table, then B onto A and C onto B" in {
      simpleBlocksWorld.isSolution(
        actions(simpleBlocksWorld, "ToTable(A, B)", "FromTable(B, A)", "FromTable(C, B)")
      ) must beTrue
    }
    "be solved by SATPLAN with the same plan" in {
      SATPlan(simpleBlocksWorld, 3).map(_.map(_.toString)) must
        beSome(List("ToTable(A, B)", "FromTable(B, A)", "FromTable(C, B)"))
    }
  }

  "the shopping problem" should {
    "be solved by going to the supermarket first" in {
      shopping.isSolution(
        actions(shopping, "Go(Home, SM)", "Buy(Banana, SM)", "Buy(Milk, SM)", "Go(SM, HW)", "Buy(Drill, HW)")
      ) must beTrue
    }
    "be solved by going to the hardware store first" in {
      shopping.isSolution(
        actions(shopping, "Go(Home, HW)", "Buy(Drill, HW)", "Go(HW, SM)", "Buy(Banana, SM)", "Buy(Milk, SM)")
      ) must beTrue
    }
    "not be solved without going to the hardware store" in {
      shopping.isSolution(actions(shopping, "Go(Home, SM)", "Buy(Banana, SM)", "Buy(Milk, SM)")) must beFalse
    }
  }

  "the socks and shoes problem" should {
    "be solved by each sock before its shoe" in {
      socksAndShoes.isSolution(actions(socksAndShoes, "RightSock", "RightShoe", "LeftSock", "LeftShoe")) must beTrue
    }
    "not let a shoe go on before its sock" in {
      socksAndShoes.isSolution(actions(socksAndShoes, "RightShoe", "RightSock", "LeftSock", "LeftShoe")) must beFalse
    }
    "be solved by SATPLAN in four steps" in {
      val plan = SATPlan(socksAndShoes, 4)
      (plan.map(socksAndShoes.isSolution), plan.map(_.size)) must_== ((Some(true), Some(4)))
    }
  }
}
