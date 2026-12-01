package aima.core.exercises

import aima.core.planning.GoToSFO._
import aima.core.logic.fol.{Constant, Variable}
import aima.core.planning.PlanningProblems.{atom, neg, pos}
import aima.core.planning.{
  ActionSchema,
  AngelicDescription,
  AngelicHierarchy,
  AngelicSearch,
  ForwardPlanner,
  PlanStep,
  PlanningProblem,
  PlanningProblems
}
import org.specs2.mutable.Specification

/**
 * Tests of the exercises of chapter 11 (Planning and Acting in the Real World) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises11Spec extends Specification {

  // 11-Planning-And-Acting-In-The-Real-World/ex_5
  "ch11_ex5: the pessimistic reachable set of every HLA sequence is a subset of the optimistic one" in {
    // Go may end at SFO or at its long-term parking, and surely ends at SFO only by taxi, which needs no car
    val optimistic = Map(
      go  -> AngelicDescription(List(at(Home)), delete = Set(atom("At", Home)), possiblyAdd = Set(atom("At", SFO), atom("At", SFOLTP))),
      act -> AngelicDescription(List(at(Home)), delete = Set(atom("At", Home)), possiblyAdd = Set(atom("At", HNL), atom("At", SFO)))
    )
    val pessimistic = Map(
      go  -> AngelicDescription(List(at(Home)), add = Set(atom("At", SFO)), delete = Set(atom("At", Home))),
      act -> AngelicDescription(List(at(Home)), add = Set(atom("At", HNL)), delete = Set(atom("At", Home)))
    )
    val angelic = AngelicHierarchy(library, optimistic, pessimistic)
    val sequences: List[List[PlanStep]] =
      List(List(go), List(act), List(go, fly), List(drive, shuttle), List(taxi, fly), List(go, go), List(act, act))
    (for {
      initial  <- List(withCar, withoutCar)
      sequence <- sequences
    } yield {
      val minus = AngelicSearch.reachMinus(angelic, initial, sequence)
      val plus  = AngelicSearch.reachPlus(angelic, initial, sequence)
      minus.subsetOf(plus)
    }).forall(identity) must beTrue
    AngelicSearch.reachMinus(angelic, withoutCar, List(go, fly)) must beEqualTo(Set(Set(atom("At", HNL))))
    AngelicSearch.reachPlus(angelic, withoutCar, List(go)).size must beEqualTo(4)
    // as in the community answer, from At(Home) and Have(Cash): 4 optimistic and 2 pessimistic states after the HLA,
    // and the pessimistic set contains a goal state
    val start       = Set(atom("At", Home), atom("Have", Constant("Cash")))
    val possibly    = AngelicDescription(List(at(Home)), possiblyAdd = Set(atom("At", SFO)), possiblyDelete = Set(atom("At", Home)))
    val surely      = AngelicDescription(List(at(Home)), delete = Set(atom("At", Home)), possiblyAdd = Set(atom("At", SFO)))
    val (opt, pes)  = (possibly.reach(start), surely.reach(start))
    (opt.size, pes.size) must beEqualTo((4, 2))
    pes.subsetOf(opt) must beTrue
    pes.exists(_.contains(atom("At", SFO))) must beTrue
  }

  // 11-Planning-And-Acting-In-The-Real-World/ex_7
  "ch11_ex7: swapping two registers takes three assignments through a temporary one" in {
    val List(r1, r2, t, va, vb, vz) = List("R1", "R2", "T", "Va", "Vb", "Vz").map(Constant(_))
    val List(x, y, v, w)            = List("x", "y", "v", "w").map(Variable(_))
    val problem = PlanningProblem(
      Set(atom("Value", r1, va), atom("Value", r2, vb), atom("Value", t, vz)) ++
        List(r1, r2, t).map(atom("Register", _)) ++ List(va, vb, vz).map(atom("Val", _)),
      List(pos("Value", r1, vb), pos("Value", r2, va)),
      List(
        ActionSchema("Assign", List(x, y, v, w),
          List(pos("Value", y, v), pos("Value", x, w), pos("Register", x), pos("Register", y), pos("Val", v), pos("Val", w)),
          List(pos("Value", x, v), neg("Value", x, w)))
      )
    )
    val plan = ForwardPlanner(problem)
    plan.map(_.size) must beSome(3)
    plan.exists(problem.isSolution) must beTrue
    plan.exists(_.exists(_.args.headOption.contains(t))) must beTrue
    // as in the community answer: no plan with only the two registers
    val withoutTemporary = problem.copy(initial = problem.initial -- Set(atom("Value", t, vz), atom("Register", t)))
    ForwardPlanner(withoutTemporary) must beNone
  }

  import Exercises11Parity._

  // 11-Planning-And-Acting-In-The-Real-World/ex_3
  "ch11_ex3: the summarized preconditions and effects of an HLA act as its primitive steps from every state" in {
    val steps = List(
      StripsStep(Set("AtHome", "HaveCar"), Set("AtParking"), Set("AtHome")),
      StripsStep(Set("AtParking"), Set("AtSFO"), Set("AtParking")),
      StripsStep(Set("AtSFO", "HaveCash"), Set("HaveTicket"), Set("HaveCash"))
    )
    val hla     = summarise(steps)
    // as in the community answer: Pre collects the preconditions no earlier step supplies, Eff the net effect
    hla must beEqualTo(
      StripsStep(Set("AtHome", "HaveCar", "HaveCash"), Set("AtSFO", "HaveTicket"), Set("AtHome", "AtParking", "HaveCash"))
    )
    val fluents = steps.flatMap(s => s.pre ++ s.add ++ s.delete).distinct.sorted
    (0 to fluents.size).forall { r =>
      fluents.combinations(r).forall { chosen =>
        val state = chosen.toSet
        val primitive = steps.foldLeft(Option(state))((st, step) => st.flatMap(applyStep(_, step)))
        applyStep(state, hla) == primitive
      }
    } must beTrue
  }

  // 11-Planning-And-Acting-In-The-Real-World/ex_10
  "ch11_ex10: one Move schema with conditional effects solves the blocks problems in as many steps as two schemas" in {
    val (a, b, c, table) = (Constant("A"), Constant("B"), Constant("C"), Constant("Table"))
    val problems = List(
      (Set(atom("On", c, a), atom("On", a, table), atom("On", b, table), atom("Clear", c), atom("Clear", b)),
        List(pos("On", a, b), pos("On", b, c)), List(a, b, c)),
      (Set(atom("On", a, b), atom("On", b, table), atom("Clear", a)), List(pos("On", b, a)), List(a, b))
    )
    problems.forall {
      case (initial, goal, blocks) =>
        val twoSchemas = ForwardPlanner(PlanningProblems.blocksWorldOf(initial, goal, blocks)).map(_.size)
        val names      = blocks.map(_.name)
        val start      = initial.map(p => (p.name :: p.args.map(_.toString)).mkString(" "))
        val target     = goal.map(l => (l.atom.name :: l.atom.args.map(_.toString)).mkString(" ")).toSet
        twoSchemas == conditionalPlanLength(start, target, names)
    } must beTrue
    problems.map { case (initial, goal, blocks) => ForwardPlanner(PlanningProblems.blocksWorldOf(initial, goal, blocks)).map(_.size) } must
      beEqualTo(List(Some(3), Some(2))) // as in the community answer
  }

  // 11-Planning-And-Acting-In-The-Real-World/ex_14
  "ch11_ex14: drinking and then medicating cures both possible worlds without side effect" in {
    val belief = Set((true, false, false), (false, true, false))
    cured(belief.map(drink).map(medicate)) must beTrue
    // medicating first gives the dehydrated patient the side effect
    cured(belief.map(medicate).map(drink)) must beFalse
    // as in the community answer: Drink gives the two worlds (~Dehydrated, ~Disease) and (~Dehydrated, Disease), and
    // neither action alone cures
    belief.map(drink) must beEqualTo(Set((false, false, false), (false, true, false)))
    (cured(belief.map(drink)), cured(belief.map(medicate))) must beEqualTo((false, false))
  }

  // 11-Planning-And-Acting-In-The-Real-World/ex_15
  "ch11_ex15: with a test, AND-OR search cures both worlds and medicates only where there is the disease" in {
    val start = Set((true, false, false), (false, true, false))
    val plan  = orSearch(start, Nil)
    plan.map(_.action) must beSome("Test")
    def used(belief: Set[World], p: MedicationPlan, acc: List[String]): List[List[String]] =
      if (cured(belief)) List(acc)
      else medicationResults(belief, p.action).flatMap(b => used(b, p.branches(b), acc :+ p.action))
    val branches = plan.toList.flatMap(used(start, _, Nil))
    branches.size must beEqualTo(2)
    val (disease, dehydration) = (branches.head, branches(1))
    disease must contain("Medicate")
    dehydration must not(contain("Medicate"))
    // as in the community answer: Test, then Medicate or Drink
    branches.toSet must beEqualTo(Set(List("Test", "Medicate"), List("Test", "Drink")))
  }

  // 11-Planning-And-Acting-In-The-Real-World/ex_9
  "ch11_ex9: Flip maps a 1-CNF belief state to a 1-CNF one" in {
    import aima.core.logic.propositional.{Sentence, Symbol => P, TTEntails}
    // as in the community answer: Flip (when L: ~L, when ~L: L) maps a 1-CNF belief state to a 1-CNF one, with L
    // negated if it is known and the belief state unchanged if it is not
    val List(l0, m0, l1, m1) = List("L0", "M0", "L1", "M1").map(P(_))
    val flip                 = (l1 <=> !l0) & (m1 <=> m0)
    def literal(s: P, v: Boolean): Sentence = if (v) s else !s
    def possibleAfter(belief: Sentence): Set[(Boolean, Boolean)] =
      (for { l <- List(true, false); m <- List(true, false) } yield (l, m)).filterNot {
        case (l, m) => TTEntails(flip & belief, !(literal(l1, l) & literal(m1, m)))
      }.toSet
    List[(Sentence, Sentence)]((l0 & m0, !l1 & m1), (!l0 & m0, l1 & m1), (m0, m1), (!m0, !m1)).forall {
      case (belief, after) =>
        val expected = (for { l <- List(true, false); m <- List(true, false) } yield (l, m)).filter {
          case (l, m) => after.isTrueIn(Map(l1 -> l, m1 -> m)).contains(true)
        }.toSet
        possibleAfter(belief) == expected
    } must beTrue
  }
}

/** The steps, the conditional effects and the medication problem of the exercises of chapter 11. */
object Exercises11Parity {

  final case class StripsStep(pre: Set[String], add: Set[String], delete: Set[String])

  def applyStep(state: Set[String], step: StripsStep): Option[Set[String]] =
    if (step.pre.subsetOf(state)) Some(state -- step.delete ++ step.add) else None

  /** The preconditions and effects of a sequence of steps taken as one: a precondition is needed unless an earlier
    * step provides it.
    */
  def summarise(steps: List[StripsStep]): StripsStep =
    steps.foldLeft(StripsStep(Set.empty, Set.empty, Set.empty)) { (acc, s) =>
      StripsStep(acc.pre ++ (s.pre -- acc.add), acc.add -- s.delete ++ s.add, acc.delete -- s.add ++ s.delete)
    }

  /** The successors under the single schema Move(b, x, y), with the effect Clear(x) when x is not the table and
    * not Clear(y) when y is not; the facts are strings like "On A B".
    */
  def moves(state: Set[String], blocks: List[String]): List[Set[String]] =
    for {
      b <- blocks
      x <- blocks :+ "Table"
      y <- blocks :+ "Table"
      if Set(b, x, y).size == 3 && state.contains(s"On $b $x") && state.contains(s"Clear $b") &&
        (y == "Table" || state.contains(s"Clear $y"))
    } yield {
      val moved = state - s"On $b $x" + s"On $b $y"
      val freed = if (x != "Table") moved + s"Clear $x" else moved
      if (y != "Table") freed - s"Clear $y" else freed
    }

  def conditionalPlanLength(start: Set[String], goal: Set[String], blocks: List[String]): Option[Int] = {
    @scala.annotation.tailrec
    def loop(frontier: List[(Set[String], Int)], seen: Set[Set[String]]): Option[Int] = frontier match {
      case Nil                                      => None
      case (s, d) :: _ if goal.subsetOf(s)          => Some(d)
      case (s, d) :: rest =>
        val next = moves(s, blocks).filterNot(seen.contains).distinct
        loop(rest ++ next.map(n => (n, d + 1)), seen ++ next)
    }
    loop(List((start, 0)), Set(start))
  }

  /** A world of the medication problem: dehydrated, disease, side effect. */
  type World = (Boolean, Boolean, Boolean)

  def drink(w: World): World    = (false, w._2, w._3)
  def medicate(w: World): World = (w._1, false, w._3 || w._1)
  def cured(belief: Set[World]): Boolean = belief.forall(w => !w._1 && !w._2 && !w._3)

  val medicationActions: List[String] = List("Test", "Medicate", "Drink")

  /** The belief states after the action: Test splits the belief by the culture. */
  def medicationResults(belief: Set[World], action: String): List[Set[World]] = action match {
    case "Test"     => List(belief.filter(_._2), belief.filterNot(_._2)).filter(_.nonEmpty)
    case "Medicate" => List(belief.map(medicate))
    case _          => List(belief.map(drink))
  }

  final case class MedicationPlan(action: String, branches: Map[Set[World], MedicationPlan])

  /** AND-OR search over the belief states; a cured belief needs no plan (None marks failure, a plan of no step is
    * represented by the absence of the belief in the branches).
    */
  def orSearch(belief: Set[World], path: List[Set[World]]): Option[MedicationPlan] =
    if (path.contains(belief)) None
    else
      medicationActions.iterator.map { action =>
        val outcomes = medicationResults(belief, action)
        val plans = outcomes.map { o =>
          if (cured(o)) Some(o -> MedicationPlan("", Map.empty)) else orSearch(o, belief :: path).map(o -> _)
        }
        if (plans.forall(_.isDefined)) Some(MedicationPlan(action, plans.flatten.toMap)) else None
      }.collectFirst { case Some(p) => p }
}
