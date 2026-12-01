package aima.core.exercises

import aima.core.logic.fol.{Constant, Predicate, Term, Variable}
import aima.core.planning.PlanningProblems.{atom, neg, pos}
import aima.core.planning._
import org.specs2.mutable.Specification

/**
 * Tests of the exercises of chapter 10 (Classical Planning) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises10Spec extends Specification {

  // 10-Classical-Planning/ex_3
  "ch10_ex3: the applicable Fly actions are those of each plane from its airport to any airport" in {
    val (p1, p2, jfk, sfo) = (Constant("P1"), Constant("P2"), Constant("JFK"), Constant("SFO"))
    val state: State = Set(
      atom("At", p1, jfk),
      atom("At", p2, sfo),
      atom("Plane", p1),
      atom("Plane", p2),
      atom("Airport", jfk),
      atom("Airport", sfo)
    )
    val applicable = PlanningProblems.airCargo.groundActions
      .filter(a => a.name == "Fly" && a.isApplicable(state))
      .map(_.args)
      .toSet
    val enumerated: Set[List[Term]] = for {
      plane   <- state.filter(_.name == "Plane").map(_.args.head)
      at      <- state.filter(p => p.name == "At" && p.args.head == plane)
      airport <- state.filter(_.name == "Airport").map(_.args.head)
      if airport != at.args(1)
    } yield List(plane, at.args(1), airport)
    // the schemas are grounded with distinct objects, so that a plane never flies to the airport it is at
    applicable must beEqualTo(enumerated)
    applicable.size must beEqualTo(2)
    // the two flights of the community answer; its two more with from = to are not ground actions here
    applicable must beEqualTo(Set(List[Term](p1, jfk, sfo), List[Term](p2, sfo, jfk)))
  }

  // 10-Classical-Planning/ex_8
  "ch10_ex8: planners solve the Sussman anomaly, while solving its two subgoals one after the other does not" in {
    val problem = PlanningProblems.threeBlockTower
    ForwardPlanner(problem).exists(problem.isSolution) must beTrue
    // as in the community answer: the three-step plan
    ForwardPlanner(problem).map(_.map(_.name)) must beSome(List("MoveToTable", "Move", "Move"))
    GraphPlan(problem).map(_.flatten).exists(problem.isSolution) must beTrue
    PartialOrderPlanner(problem).exists(problem.isSolution) must beTrue
    val List(first, second) = problem.goal
    def inSequence(g1: Literal, g2: Literal): Option[State] =
      for {
        plan1 <- ForwardPlanner(problem.copy(goal = List(g1)))
        state <- problem.result(problem.initial, plan1)
        plan2 <- ForwardPlanner(problem.copy(initial = state, goal = List(g2)))
        last  <- problem.result(state, plan2)
      } yield last
    inSequence(first, second).map(problem.isGoal) must beSome(false)
    inSequence(second, first).map(problem.isGoal) must beSome(false)
  }

  // 10-Classical-Planning/ex_10
  "ch10_ex10: the planning graph of the air cargo problem grows monotonically, with symmetric mutexes" in {
    val problem = PlanningProblems.airCargo
    val graph   = Iterator.iterate(PlanningGraph(problem))(_.expand).drop(3).next()
    graph.literals.head must beEqualTo(problem.literals(problem.initial))
    graph.literals.zip(graph.literals.drop(1)).forall { case (s, next) => s.subsetOf(next) } must beTrue
    graph.literals.indices.forall { level =>
      val ls = graph.literals(level).toList
      ls.forall(l1 => ls.forall(l2 => graph.isMutex(level, l1, l2) == graph.isMutex(level, l2, l1)))
    } must beTrue
    graph.literals(3).contains(pos("At", Constant("C1"), Constant("JFK"))) must beTrue
    // as in the community answer, on the planning graph of the answer (positive literals, Not literals for the negative
    // effects): literals per level, actions per level besides the persistence actions, the 16 mutexes of S1, and the
    // goal first in S3
    import Exercises10Partial.AnswerGraph
    val levels = Iterator.iterate(AnswerGraph.start(problem))(AnswerGraph.expand(problem, _)).take(4).toList
    levels.take(3).map(_.literals.size) must beEqualTo(List(10, 18, 24))
    levels.take(2).map(AnswerGraph.actions(problem, _).size) must beEqualTo(List(4, 10))
    levels(1).mutexes.size must beEqualTo(16)
    val goals = List(atom("At", Constant("C1"), Constant("JFK")), atom("At", Constant("C2"), Constant("SFO")))
    goals.exists(levels(2).literals.contains) must beFalse
    goals.forall(levels(3).literals.contains) must beTrue
    levels(1).mutexes.contains(Set(atom("At", Constant("C1"), Constant("SFO")), atom("NotAt", Constant("C1"), Constant("SFO")))) must beTrue
    levels(1).mutexes.contains(Set(atom("At", Constant("C1"), Constant("SFO")), atom("In", Constant("C1"), Constant("P1")))) must beTrue
  }

  import Exercises10Partial._

  // 10-Classical-Planning/ex_1
  "ch10_ex1: with EmptyHand the robot never holds two objects, and its plan carries both of them" in {
    val (robot, r1, r2, o1, o2) = (c("Robot"), c("R1"), c("R2"), c("O1"), c("O2"))
    val (x, y, o)               = (Variable("x"), Variable("y"), Variable("o"))
    val problem = PlanningProblem(
      Set(atom("At", robot, r1), atom("At", o1, r1), atom("At", o2, r1), atom("EmptyHand"), atom("Room", r1),
        atom("Room", r2), atom("Obj", o1), atom("Obj", o2)),
      List(pos("At", o1, r2), pos("At", o2, r2)),
      List(
        ActionSchema("Go", List(x, y), List(pos("At", robot, x), pos("Room", x), pos("Room", y)),
          List(neg("At", robot, x), pos("At", robot, y))),
        ActionSchema("Pick", List(o, x), List(pos("At", robot, x), pos("At", o, x), pos("EmptyHand"), pos("Obj", o), pos("Room", x)),
          List(neg("At", o, x), pos("Holding", o), neg("EmptyHand"))),
        ActionSchema("Drop", List(o, x), List(pos("At", robot, x), pos("Holding", o), pos("Obj", o), pos("Room", x)),
          List(pos("At", o, x), neg("Holding", o), pos("EmptyHand")))
      )
    )
    val plan   = ForwardPlanner(problem)
    val states = plan.toList.flatMap(p => p.scanLeft(problem.initial)((s, a) => a.result(s)))
    plan.exists(problem.isSolution) must beTrue
    states.forall(s => s.count(_.name == "Holding") <= 1) must beTrue
    // as in the community answer: one object at a time, so three trips
    plan.map(_.map(_.name).sorted) must beSome(List("Drop", "Drop", "Go", "Go", "Go", "Pick", "Pick"))
  }

  // 10-Classical-Planning/ex_4
  "ch10_ex4: the monkey pushes the box under the bananas, climbs and grasps them" in {
    val (monkey, bananas, box) = (c("Monkey"), c("Bananas"), c("Box"))
    val places                 = List("A", "B", "C").map(c)
    val (x, y, b, o)           = (Variable("x"), Variable("y"), Variable("b"), Variable("o"))
    val problem = PlanningProblem(
      Set(atom("At", monkey, places(0)), atom("At", bananas, places(1)), atom("At", box, places(2)), atom("Low"),
        atom("Box", box), atom("Banana", bananas)) ++ places.map(atom("Place", _)),
      List(pos("Have", bananas)),
      List(
        ActionSchema("Go", List(x, y), List(pos("At", monkey, x), pos("Low"), pos("Place", x), pos("Place", y)),
          List(pos("At", monkey, y), neg("At", monkey, x))),
        ActionSchema("Push", List(b, x, y),
          List(pos("At", monkey, x), pos("At", b, x), pos("Low"), pos("Box", b), pos("Place", x), pos("Place", y)),
          List(pos("At", monkey, y), pos("At", b, y), neg("At", monkey, x), neg("At", b, x))),
        ActionSchema("ClimbUp", List(b, x), List(pos("At", monkey, x), pos("At", b, x), pos("Low"), pos("Box", b), pos("Place", x)),
          List(pos("High"), neg("Low"))),
        ActionSchema("ClimbDown", List(b, x), List(pos("At", monkey, x), pos("At", b, x), pos("High"), pos("Box", b), pos("Place", x)),
          List(pos("Low"), neg("High"))),
        ActionSchema("Grasp", List(o, x), List(pos("At", monkey, x), pos("At", o, x), pos("High"), pos("Banana", o), pos("Place", x)),
          List(pos("Have", o)))
      )
    )
    val plan = ForwardPlanner(problem)
    plan.exists(problem.isSolution) must beTrue
    plan.map(_.map(_.name)) must beSome(List("Go", "Push", "ClimbUp", "Grasp"))
    // as in the community answer: grab the bananas and leave the box where it was
    val back = ForwardPlanner(problem.copy(goal = List(pos("Have", bananas), pos("At", box, places(2)))))
    back.map(_.map(_.name)) must beSome(List("Go", "Push", "ClimbUp", "Grasp", "ClimbDown", "Push"))
  }

  // 10-Classical-Planning/ex_5
  "ch10_ex5: Shakey puts Box2 in Room2, every action applicable when it is taken" in {
    val (shakey, floor, corridor) = (c("Shakey"), c("Floor"), c("Corridor"))
    val rooms                     = (1 to 4).toList.map(i => c(s"Room$i"))
    val boxes                     = (1 to 3).toList.map(i => c(s"Box$i"))
    val (x, y, b, s)              = (Variable("x"), Variable("y"), Variable("b"), Variable("s"))
    val initial = Set(atom("At", shakey, rooms(2)), atom("On", shakey, floor), atom("At", boxes(0), rooms(0)),
      atom("At", boxes(1), rooms(0)), atom("At", boxes(2), rooms(3)), atom("Switch", c("S2"), rooms(1))) ++
      boxes.map(atom("Box", _)) ++ rooms.flatMap(r => List(atom("Connected", r, corridor), atom("Connected", corridor, r)))
    val problem = PlanningProblem(
      initial,
      List(pos("At", boxes(1), rooms(1))),
      List(
        ActionSchema("Go", List(x, y), List(pos("At", shakey, x), pos("Connected", x, y), pos("On", shakey, floor)),
          List(pos("At", shakey, y), neg("At", shakey, x))),
        ActionSchema("Push", List(b, x, y),
          List(pos("At", shakey, x), pos("At", b, x), pos("Box", b), pos("Connected", x, y), pos("On", shakey, floor)),
          List(pos("At", b, y), pos("At", shakey, y), neg("At", b, x), neg("At", shakey, x))),
        ActionSchema("ClimbUp", List(b, x), List(pos("At", shakey, x), pos("At", b, x), pos("Box", b), pos("On", shakey, floor)),
          List(pos("On", shakey, b), neg("On", shakey, floor))),
        ActionSchema("ClimbDown", List(b), List(pos("On", shakey, b), pos("Box", b)),
          List(pos("On", shakey, floor), neg("On", shakey, b))),
        ActionSchema("TurnOn", List(s, b, x),
          List(pos("On", shakey, b), pos("Box", b), pos("At", b, x), pos("Switch", s, x), neg("LightOn", s)),
          List(pos("LightOn", s)))
      )
    )
    val plan = ForwardPlanner(problem)
    plan.isDefined must beTrue
    val applicable = plan.toList.flatten.foldLeft(Option(problem.initial)) { (state, a) =>
      state.filter(a.isApplicable).map(a.result)
    }
    applicable.exists(_.contains(atom("At", boxes(1), rooms(1)))) must beTrue
    // as in the community answer, on the formulation of the answer: locations in rooms, a door D12 in both rooms
    val List(l1, d12, l2, r1, r2, box2) = List("L1", "D12", "L2", "R1", "R2", "Box2").map(c)
    val r = Variable("r")
    val answerShakey = PlanningProblem(
      Set(atom("At", shakey, l1), atom("At", box2, l1), atom("In", l1, r1), atom("In", d12, r1), atom("In", d12, r2),
        atom("In", l2, r2), atom("Box", box2), atom("OnFloor"), atom("Loc", l1), atom("Loc", d12), atom("Loc", l2),
        atom("Room", r1), atom("Room", r2)),
      List(pos("At", box2, l2)),
      List(
        ActionSchema("Go", List(x, y, r),
          List(pos("At", shakey, x), pos("In", x, r), pos("In", y, r), pos("OnFloor"), pos("Loc", x), pos("Loc", y), pos("Room", r)),
          List(pos("At", shakey, y), neg("At", shakey, x))),
        ActionSchema("Push", List(b, x, y, r),
          List(pos("At", shakey, x), pos("At", b, x), pos("Box", b), pos("In", x, r), pos("In", y, r), pos("OnFloor"),
            pos("Loc", x), pos("Loc", y), pos("Room", r)),
          List(pos("At", b, y), pos("At", shakey, y), neg("At", b, x), neg("At", shakey, x)))
      )
    )
    ForwardPlanner(answerShakey).map(_.map(_.toString)) must beSome(List("Push(Box2, L1, D12, R1)", "Push(Box2, D12, L2, R2)"))
  }

  // 10-Classical-Planning/ex_11
  "ch10_ex11: literals missing from the leveled-off planning graph are unreachable, and levels bound plan lengths" in {
    List(PlanningProblems.spareTire, PlanningProblems.haveCakeAndEatCakeToo, PlanningProblems.simpleBlocksWorld,
      PlanningProblems.threeBlockTower).forall { problem =>
      val graph = Iterator.iterate(PlanningGraph(problem))(_.expand).dropWhile(g => !g.leveledOff).next()
      def levelOf(l: Literal): Int = graph.literals.indexWhere(_.contains(l))
      bfsDepths(problem).forall { case (atom, depth) => levelOf(Literal(atom)) >= 0 && levelOf(Literal(atom)) <= depth }
    } must beTrue
    // as in the community answer, on the planning graph of the answer, which levels off after one level
    val cakeProblem = PlanningProblems.haveCakeAndEatCakeToo
    val cakeLevels  = Iterator.iterate(AnswerGraph.start(cakeProblem))(AnswerGraph.expand(cakeProblem, _)).take(5).toList
    cakeLevels(4).literals must beEqualTo(cakeLevels(3).literals)
    val cake = Constant("Cake")
    cakeLevels(4).literals must beEqualTo(Set(atom("Have", cake), atom("Eaten", cake), atom("NotHave", cake)))
    bfsDepths(cakeProblem).get(atom("Eaten", cake)) must beSome(1)
  }

  // 10-Classical-Planning/ex_16
  "ch10_ex16: under the successor-state axioms an illegal Shoot leaves the state unchanged" in {
    import aima.core.logic.propositional.{Symbol => P, TTEntails}
    val List(haveArrow0, haveArrow1, shoot0, alive0, alive1) =
      List("HaveArrow0", "HaveArrow1", "Shoot0", "WumpusAlive0", "WumpusAlive1").map(P(_))
    val axioms  = (haveArrow1 <=> (haveArrow0 & !shoot0)) & (alive1 <=> (alive0 & !(shoot0 & haveArrow0)))
    val illegal = axioms & !haveArrow0 & shoot0 & alive0
    TTEntails(illegal, !haveArrow1 & alive1) must beTrue
    // as in the community answer: with the arrow the same axioms kill the wumpus
    TTEntails(axioms & haveArrow0 & shoot0 & alive0, !haveArrow1 & !alive1) must beTrue
  }

  // 10-Classical-Planning/ex_18
  "ch10_ex18: one SAT call with the goal at some step finds a plan within the horizon, and none when it is too short" in {
    val transitions = Map(
      "A" -> Map("Left" -> "A", "Right" -> "B"),
      "B" -> Map("Left" -> "A", "Right" -> "C"),
      "C" -> Map("Left" -> "B", "Right" -> "C")
    )
    val plan = Exercises10Parity.satPlanDisjunctive(transitions, "A", "C", 4)
    val visited = plan.toList.flatMap(_.scanLeft("A")((s, a) => transitions(s)(a)))
    visited must contain("C")
    Exercises10Parity.satPlanDisjunctive(transitions, "A", "C", 1) must beNone
    // as in the community answer: with T_max = 2 the plan is Right, Right
    Exercises10Parity.satPlanDisjunctive(transitions, "A", "C", 2) must beSome(List("Right", "Right"))
  }
}

/** Helpers of the exercises of chapter 10. */
object Exercises10Partial {
  def c(name: String): Constant = Constant(name)

  /** The planning graph of the community answers, as aima-python builds it: a level holds the positive literals and,
    * for the negative ones, Not literals; its actions are the persistence actions and the ground actions whose
    * preconditions are in it and not pairwise mutex; the mutexes of the next level are the pairs whose supporting
    * actions are all pairwise mutex, and the pairs of a literal and its negation among the literals of this level.
    */
  final case class AnswerLevel(literals: Set[Predicate], mutexes: Set[Set[Predicate]])

  object AnswerGraph {
    private def asPredicate(l: Literal): Predicate = if (l.positive) l.atom else Predicate("Not" + l.atom.name, l.atom.args)
    private def negate(p: Predicate): Predicate =
      if (p.name.startsWith("Not")) Predicate(p.name.drop(3), p.args) else Predicate("Not" + p.name, p.args)

    def start(problem: PlanningProblem): AnswerLevel = AnswerLevel(problem.initial, Set.empty)

    /** The actions of the level as (name, preconditions, effects), the persistence actions first, with their mutexes,
      * before the actions whose preconditions are mutex are removed.
      */
    private def candidates(problem: PlanningProblem, level: AnswerLevel): List[(String, List[Predicate], List[Predicate])] =
      level.literals.toList.map(p => ("P" + p, List(p), List(p))) ++
        problem.groundActions.filter(a => a.precond.map(asPredicate).forall(level.literals.contains))
          .map(a => (a.toString, a.precond.map(asPredicate), a.effect.map(asPredicate)))

    private def valid(problem: PlanningProblem, level: AnswerLevel): List[(String, List[Predicate], List[Predicate])] =
      candidates(problem, level).filterNot { a =>
        a._2.combinations(2).exists { case List(p, q) => level.mutexes.contains(Set(p, q)); case _ => false }
      }

    /** The ground actions of the level, besides the persistence actions. */
    def actions(problem: PlanningProblem, level: AnswerLevel): List[String] =
      valid(problem, level).map(_._1).filterNot(name => level.literals.exists(p => name == "P" + p))

    def expand(problem: PlanningProblem, level: AnswerLevel): AnswerLevel = {
      val all = candidates(problem, level)
      def mutex(p: Predicate, q: Predicate): Boolean = level.mutexes.contains(Set(p, q))
      val actionMutexes: Set[Set[String]] = all.combinations(2).toList.collect {
        case List(a1, a2)
            if a1._2.exists(p => a2._2.exists(q => mutex(p, q))) ||
              a1._2.exists(p => a2._3.contains(negate(p))) || a2._2.exists(p => a1._3.contains(negate(p))) ||
              a1._3.exists(e => a2._3.contains(negate(e))) =>
          Set(a1._1, a2._1)
      }.toSet
      val supporters = valid(problem, level).flatMap(a => a._3.map(_ -> a._1)).groupMap(_._1)(_._2)
      val support = supporters.keySet.toList.combinations(2).toList.collect {
        case List(s1, s2) if supporters(s1).forall(a1 => supporters(s2).forall(a2 => a1 != a2 && actionMutexes.contains(Set(a1, a2)))) =>
          Set(s1, s2)
      }.toSet
      val negations = level.literals.filter(p => level.literals.contains(negate(p))).map(p => Set(p, negate(p)))
      AnswerLevel(supporters.keySet, support ++ negations)
    }
  }

  /** The depth at which breadth-first search over the states first reaches each fluent atom. */
  def bfsDepths(problem: PlanningProblem): Map[Predicate, Int] = {
    @scala.annotation.tailrec
    def loop(frontier: List[State], seen: Set[State], depth: Int, found: Map[Predicate, Int]): Map[Predicate, Int] =
      if (frontier.isEmpty) found
      else {
        val reached = frontier.foldLeft(found) { (acc, s) =>
          s.filter(problem.isFluent).foldLeft(acc)((m, p) => if (m.contains(p)) m else m.updated(p, depth))
        }
        val next = frontier
          .flatMap(s => problem.groundActions.filter(_.isApplicable(s)).map(_.result(s)))
          .distinct
          .filterNot(seen.contains)
        loop(next, seen ++ next, depth + 1, reached)
      }
    loop(List(problem.initial), Set(problem.initial), 0, Map.empty)
  }
}

/** SATPLAN with a disjunctive goal, for exercise 10.18. */
object Exercises10Parity {
  import aima.core.logic.propositional.{Clause, DPLLSatisfiable, Literal => Lit, Symbol => P}

  /** One SAT call: the state symbols S_s_t and the action symbols A_a_t, with the goal holding at some step. */
  def satPlanDisjunctive(transitions: Map[String, Map[String, String]], init: String, goal: String, tMax: Int)
      : Option[List[String]] = {
    val states  = transitions.keys.toList.sorted
    val actions = transitions.values.flatMap(_.keys).toList.distinct.sorted
    def s(x: String, t: Int): P = P(s"S_${x}_$t")
    def a(x: String, t: Int): P = P(s"A_${x}_$t")
    def pos(p: P): Lit = Lit(p)
    def neg(p: P): Lit = Lit(p, positive = false)
    val initial: List[Clause] = Set(pos(s(init, 0))) :: states.filterNot(_ == init).map(x => Set(neg(s(x, 0))))
    val steps: List[Clause] = (0 until tMax).toList.flatMap { t =>
      val oneAction  = Set(actions.map(x => pos(a(x, t))): _*)
      val atMostOne  = actions.combinations(2).map { case List(x, y) => Set(neg(a(x, t)), neg(a(y, t))); case _ => Set.empty[Lit] }
      val effects = for { x <- states; act <- actions } yield transitions(x).get(act) match {
        case Some(next) => Set(neg(s(x, t)), neg(a(act, t)), pos(s(next, t + 1)))
        case None       => Set(neg(s(x, t)), neg(a(act, t)))
      }
      val oneState = states.combinations(2).map { case List(x, y) => Set(neg(s(x, t + 1)), neg(s(y, t + 1))); case _ => Set.empty[Lit] }
      oneAction :: atMostOne.toList ++ effects ++ oneState.toList
    }
    val goalSomewhere: Clause = (0 to tMax).map(t => pos(s(goal, t))).toSet
    DPLLSatisfiable.solve((initial ++ steps :+ goalSomewhere).filter(_.nonEmpty).toSet).map { model =>
      (0 until tMax).toList.map(t => actions.find(x => model.getOrElse(a(x, t), false)).getOrElse(actions.head))
    }
  }
}
