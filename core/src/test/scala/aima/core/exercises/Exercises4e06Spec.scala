package aima.core.exercises

import aima.core.search.StateNode
import aima.core.search.csp.{AC3, AC4, BacktrackingSearch, CSP, MinConflicts, TreeCSPSolver}
import aima.core.search.problems.Romania._
import aima.core.search.uninformed.BreadthFirstSearch
import org.specs2.mutable.Specification

import scala.collection.immutable.Queue
import scala.reflect.ClassTag
import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises new in the 4th edition, chapter 6 (Constraint Satisfaction Problems), of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises4e06Spec extends Specification {
  import Exercises4e06Spec._

  // 4e/6/MDBS
  "ch4e06_ex1: backtracking seats the six people with all the constraints met" in {
    val people = List("M", "D", "B", "S", "T", "G")
    def constraint(x: String, a: Int, y: String, b: Int): Boolean =
      if (a == b) false
      else if (List((x, a), (y, b)).exists { case (v, value) => v == "G" && value != 1 && value != 6 }) false
      else if (List(Set("B", "M"), Set("B", "D"), Set("S", "T")).contains(Set(x, y))) math.abs(a - b) == 1
      else true
    val csp      = CSP[String, Int](people, people.map(p => (p, (1 to 6).toList)).toMap, allNeighbors(people), constraint)
    val solution = BacktrackingSearch(csp).get
    solutions(csp).contains(solution) must beTrue
    List(1, 6).contains(solution("G")) must beTrue
    math.abs(solution("S") - solution("T")) must_== 1
    (math.min(solution("M"), solution("D")) < solution("B") &&
    solution("B") < math.max(solution("M"), solution("D"))) must beTrue
  }

  // 4e/6/XYAC
  "ch4e06_ex2: revising X against Y keeps exactly the values of X with a support in Y" in {
    val constraint: (String, Int, String, Int) => Boolean = (x, a, _, b) => {
      val (vx, vy) = if (x == "X") (a, b) else (b, a)
      vx < vy && vx + vy > 8
    }
    val csp     = CSP[String, Int](List("X", "Y"), Map("X" -> (1 to 6).toList, "Y" -> List(2, 4, 6)), Map("X" -> List("Y"), "Y" -> List("X")), constraint)
    val revised = AC3.revise(csp, "X", "Y").getOrElse(csp)
    revised.domainOf("X") must_== (1 to 6).toList.filter(x => List(2, 4, 6).exists(y => constraint("X", x, "Y", y)))
    revised.domainOf("Y") must_== List(2, 4, 6)
  }

  // 4e/6/CPTF
  "ch4e06_ex3: the true and false statements on arc consistency and forward checking" in {
    val random = new Random(3L)
    List.fill(50)(randomCSP(random, 6, 3, 0.5, 0.4)).forall { csp =>
      var arcs    = csp.arcs
      val domains = ac3Domains(csp, arcs)
      // (viii) false: any order of the queue gives the same domains, as in the authors' answer
      val sameDomains = List.fill(3) {
        arcs = random.shuffle(arcs)
        ac3Domains(csp, arcs) == domains
      }.forall(identity)
      // (vi) true: what forward checking removes after X0 = x, arc consistency removes too
      val acWithinFC = csp.domainOf(0).forall { x =>
        val fc = BacktrackingSearch.forwardChecking[Int, Int](csp, 0, Map(0 -> x))
        AC3(csp.withDomain(0, List(x))) match {
          case Some(ac) =>
            fc.exists(f => csp.variables.forall(v => ac.domainOf(v).toSet.subsetOf(f.domainOf(v).toSet)))
          case None => true
        }
      }
      sameDomains && acWithinFC
    } must beTrue
    // (vii) false: on the chain X - Y - Z with X != Y and Y != Z, after X = 1 arc consistency removes 1 from Z
    // (through Y = {2}), forward checking does not
    val chain = CSP[String, Int](
      List("X", "Y", "Z"),
      Map("X" -> List(1, 2), "Y" -> List(1, 2), "Z" -> List(1, 2)),
      Map("X" -> List("Y"), "Y" -> List("X", "Z"), "Z" -> List("Y")),
      differentValues[String, Int]
    )
    val checked = BacktrackingSearch.forwardChecking[String, Int](chain, "X", Map("X" -> 1)).get
    checked.domainOf("Z") must_== List(1, 2)
    // (i) false: so the CSP is not arc consistent after forward checking
    isArcConsistent(checked) must beFalse
    AC3(checked.withDomain("X", List(1))).map(_.domainOf("Z")) must beSome(List(1))
    // (iv) true: two search algorithms can return different solutions
    val colors = CSP[String, Int](
      List("A", "B", "C"),
      List("A", "B", "C").map(v => (v, List(1, 2, 3))).toMap,
      Map("A" -> List("B"), "B" -> List("A"), "C" -> Nil),
      differentValues[String, Int]
    )
    val found = Set(
      BacktrackingSearch(colors),
      BacktrackingSearch(
        colors,
        BacktrackingSearch.firstUnassignedVariable[String, Int],
        BacktrackingSearch.leastConstrainingValue[String, Int],
        BacktrackingSearch.noInference[String, Int]
      )
    ) ++ List.fill(20)(MinConflicts(colors, 1000, random))
    found.size must beGreaterThan(1)
  }

  // 4e/6/FUTO
  "ch4e06_ex4: the Futoshiki puzzle, solved by search and reduced by arc consistency" in {
    val csp = futoshiki
    val solution = BacktrackingSearch(
      csp,
      BacktrackingSearch.minimumRemainingValues[String, Int],
      BacktrackingSearch.domainOrder[String, Int],
      BacktrackingSearch.forwardChecking[String, Int]
    ).get
    csp.isSolution(solution) must beTrue
    // (b) the two arcs between X14 and X24 alone keep the values AC3 keeps there
    val local = (1 to 2).foldLeft(csp) { (current, _) =>
      val once = AC3.revise(current, "X14", "X24").getOrElse(current)
      AC3.revise(once, "X24", "X14").getOrElse(once)
    }
    val ac = AC3(csp).get
    isArcConsistent(ac) must beTrue
    List("X14", "X24").forall(v => ac.domainOf(v).toSet.subsetOf(local.domainOf(v).toSet)) must beTrue
    // (c)-(e) arc consistency keeps the solution and agrees with AC4
    csp.variables.forall(v => ac.domainOf(v).contains(solution(v))) must beTrue
    val other = AC4(csp).get
    csp.variables.forall(v => other.domainOf(v).sorted == ac.domainOf(v).sorted) must beTrue
  }

  // 4e/6/ABCT
  "ch4e06_ex5: arc consistency on the triangle A != B != C != A" in {
    def triangle(domains: Map[String, List[Int]]): CSP[String, Int] =
      CSP[String, Int](List("A", "B", "C"), domains, allNeighbors(List("A", "B", "C")), differentValues[String, Int])
    val two = List("A", "B", "C").map(v => (v, List(1, 2))).toMap
    val ac3 = AC3(triangle(two))
    val ac4 = AC4(triangle(two))
    ac4.isDefined must_== ac3.isDefined
    ac3.zip(ac4).forall {
      case (x, y) => List("A", "B", "C").forall(v => x.domainOf(v).sorted == y.domainOf(v).sorted)
    } must beTrue
    ac3.exists(c => isArcConsistent(c)) must_== ac3.isDefined
    BacktrackingSearch(triangle(two)).isDefined must_== solutions(triangle(two)).nonEmpty
    // on another instance, A = 1 makes arc consistency solve the triangle
    val solved = AC3(triangle(Map("A" -> List(1), "B" -> List(1, 2, 3), "C" -> List(2, 3)))).get
    List("A", "B", "C").map(v => (v, solved.domainOf(v))).toMap must_==
      Map("A" -> List(1), "B" -> List(2, 3), "C" -> List(2, 3))
  }

  // 4e/6/RCSP
  "ch4e06_ex7: the effort of backtracking on random CSPs peaks at a critical ratio of constraints" in {
    val n      = 15
    val random = new Random(7L)
    def effort(ratio: Double): Int = {
      val csp     = randomCSP(random, n, 3, math.min(1.0, ratio / ((n - 1) / 2.0)), 0.33)
      var assigns = 0
      val counting: BacktrackingSearch.Inference[Int, Int] = (current, _, _) => {
        assigns += 1
        Some(current)
      }
      BacktrackingSearch(csp, BacktrackingSearch.firstUnassignedVariable[Int, Int], BacktrackingSearch.domainOrder[Int, Int], counting)
      assigns
    }
    val ratios = List(0.5, 1.0, 1.5, 2.0, 3.0, 4.0, 7.0)
    // the median over 20 instances, since the effort has a heavy tail even at the low ratios
    val work = ratios.map(r => median(List.fill(20)(effort(r))))
    val peak = work.indexOf(work.max)
    // the solving effort is low at both ends and peaks in a critical range, as in the authors' answer
    (0 < peak && peak < ratios.size - 1) must beTrue
    (2 * work.head < work.max && 2 * work.last < work.max) must beTrue
  }

  // 4e/6/BCTA
  "ch4e06_ex8: backtracking, forward checking and min-conflicts on the restaurant CSP" in {
    val csp = restaurant
    // (b) backtracking in alphabetical order returns the first solution in that order
    BacktrackingSearch(csp) must beSome(solutions(csp).head)
    // (c) forward checking after A = P removes exactly the values that clash with it
    val checked = BacktrackingSearch.forwardChecking[String, String](csp, "A", Map("A" -> "P")).get
    val removed = for {
      b     <- csp.neighborsOf("A")
      value <- csp.domainOf(b)
      if !checked.domainOf(b).contains(value)
    } yield (b, value)
    val clashing = for {
      b     <- csp.neighborsOf("A")
      value <- csp.domainOf(b)
      if !csp.constraint("A", "P", b, value)
    } yield (b, value)
    removed.sorted must_== clashing.sorted
    // (d) the conflicts of B are the violated constraints, and min-conflicts takes the fewest
    val current = List("A", "B", "C", "D").map(v => (v, "P")).toMap
    csp.domainOf("B").forall { b =>
      csp.conflicts("B", b, current) == csp.neighborsOf("B").count(x => !csp.constraint("B", b, x, current(x)))
    } must beTrue
    val best = MinConflicts.minConflictsValue(csp, "B", current, new Random(8L))
    csp.conflicts("B", best, current) must_== csp.domainOf("B").map(csp.conflicts("B", _, current)).min
  }

  // 4e/6/CGCS
  "ch4e06_ex9: cutset conditioning on a cycle finds a solution exactly when backtracking does" in {
    val random = new Random(9L)
    val cases = for {
      n <- (3 to 8).toList
      d <- List(2, 3)
    } yield {
      val cycle = (0 until n).map(i => (i, List((i - 1 + n) % n, (i + 1) % n))).toMap
      val allowed = (0 until n).flatMap { i =>
        val ok = (for {
          a <- (0 until d).toList
          b <- (0 until d).toList
        } yield (a, b)).filter(_ => random.nextDouble() < 0.6)
        List(((i, (i + 1) % n), ok.toSet), (((i + 1) % n, i), ok.map(_.swap).toSet))
      }.toMap
      val csp = CSP[Int, Int](
        (0 until n).toList,
        (0 until n).map(i => (i, (0 until d).toList)).toMap,
        cycle,
        (x, a, y, b) => allowed((x, y)).contains((a, b))
      )
      val result = cutsetConditioning(csp, 0)
      // the same answer as backtracking: a solution exactly when there is one
      result.isEmpty == BacktrackingSearch(csp).isEmpty && result.forall(csp.isSolution)
    }
    cases.forall(identity) must beTrue
    // the odd cycle with two colors has no solution, the one with three has
    List((2, false), (3, true)).forall {
      case (d, expected) =>
        val odd = CSP[Int, Int](
          (0 until 5).toList,
          (0 until 5).map(i => (i, (0 until d).toList)).toMap,
          (0 until 5).map(i => (i, List((i + 4) % 5, (i + 1) % 5))).toMap,
          differentValues[Int, Int]
        )
        cutsetConditioning(odd, 0).isDefined == expected
    } must beTrue
  }

  // 4e/6/SPCS
  "ch4e06_ex11: a plan of T steps as a CSP exists exactly from the length of the shortest plan" in {
    val problem  = new RomaniaRoadProblem(In(Arad), In(Bucharest))
    val states   = roadsFromCity.keys.toList.sortBy(_.name).map(c => In(c): RomaniaState)
    val shortest = romaniaBFS.search(problem, NoAction).get.size
    (1 to shortest + 1).forall { t =>
      val plan = planAsCSP(problem, states, t)
      // a plan of T steps (padded with NoOp) exists exactly from the shortest length on, as in the authors' answer
      plan.isDefined == (t >= shortest) && plan.forall { actions =>
        problem.isGoalState(actions.foldLeft(problem.initialState)(problem.result)) &&
        actions.count(_ != NoAction) >= shortest
      }
    } must beTrue
  }
}

object Exercises4e06Spec {

  def median(xs: List[Int]): Double = {
    val sorted = xs.sorted
    val k      = sorted.size / 2
    if (sorted.size % 2 == 1) sorted(k).toDouble else (sorted(k - 1) + sorted(k)) / 2.0
  }

  def differentValues[Var, Value]: (Var, Value, Var, Value) => Boolean = (_, a, _, b) => a != b

  def allNeighbors[Var](variables: List[Var]): Map[Var, List[Var]] =
    variables.map(v => (v, variables.filter(_ != v))).toMap

  /** All the complete consistent assignments, by enumeration, the first variable changing slowest. */
  def solutions[Var, Value](csp: CSP[Var, Value]): List[Map[Var, Value]] =
    csp.variables
      .foldLeft(List(Map.empty[Var, Value])) { (partial, v) =>
        for {
          assignment <- partial
          value      <- csp.domainOf(v)
        } yield assignment.updated(v, value)
      }
      .filter(csp.isSolution)

  def isArcConsistent[Var, Value](csp: CSP[Var, Value]): Boolean =
    csp.arcs.forall {
      case (x, y) => csp.domainOf(x).forall(a => csp.domainOf(y).exists(b => csp.constraint(x, a, y, b)))
    }

  /** A random binary CSP: each pair of variables is constrained with probability density, and each constraint
    * forbids a fraction tightness of the value pairs.
    */
  def randomCSP(random: Random, n: Int, d: Int, density: Double, tightness: Double): CSP[Int, Int] = {
    val pairs = for {
      a <- (0 until n).toList
      b <- (a + 1 until n).toList
    } yield (a, b)
    val constrained = pairs.filter(_ => random.nextDouble() < density)
    val allowed = constrained.flatMap {
      case (a, b) =>
        val values = for {
          x <- (0 until d).toList
          y <- (0 until d).toList
        } yield (x, y)
        val ok = random.shuffle(values).take(math.round(values.size * (1 - tightness)).toInt).toSet
        List(((a, b), ok), ((b, a), ok.map(_.swap)))
    }.toMap
    val neighbors = (0 until n).map(v => (v, constrained.collect { case (a, b) if a == v => b; case (a, b) if b == v => a })).toMap
    CSP[Int, Int]((0 until n).toList, (0 until n).map(v => (v, (0 until d).toList)).toMap, neighbors,
      (x, a, y, b) => allowed((x, y)).contains((a, b)))
  }

  /** The domains left by AC3 with the queue in the given order, None if it finds the CSP inconsistent. */
  def ac3Domains(csp: CSP[Int, Int], arcs: List[(Int, Int)]): Option[Map[Int, List[Int]]] =
    AC3(csp, Queue.from(arcs)).map(c => csp.variables.map(v => (v, c.domainOf(v).sorted)).toMap)

  /** The 4x4 Futoshiki of the figure: X11 < X12, X13 < X23, X14 < X24, X32 < X22, X32 < X42, with X34 = 3 and
    * X43 = 2 as unary constraints on the domains.
    */
  val futoshiki: CSP[String, Int] = {
    val cells = for {
      i <- (1 to 4).toList
      j <- (1 to 4).toList
    } yield s"X$i$j"
    val less = Set(("X11", "X12"), ("X13", "X23"), ("X14", "X24"), ("X32", "X22"), ("X32", "X42"))
    def aligned(a: String, b: String): Boolean = a(1) == b(1) || a(2) == b(2)
    val neighbors = cells.map(c => (c, cells.filter(d => d != c && aligned(c, d)))).toMap
    def constraint(a: String, x: Int, b: String, y: Int): Boolean =
      !(aligned(a, b) && x == y) && !(less((a, b)) && x >= y || less((b, a)) && y >= x)
    val domains = cells.map(c => (c, List(1, 2, 3, 4))).toMap ++ Map("X34" -> List(3), "X43" -> List(2))
    CSP[String, Int](cells, domains, neighbors, constraint)
  }

  /** Unary constraints as domains: B in {P, R}, C != S, D != Q. */
  val restaurant: CSP[String, String] = CSP[String, String](
    List("A", "B", "C", "D"),
    Map("A" -> List("P", "Q", "R", "S"), "B" -> List("P", "R"), "C" -> List("P", "Q", "R"), "D" -> List("P", "R", "S")),
    Map("A" -> List("B", "C"), "B" -> List("A", "C"), "C" -> List("A", "B", "D"), "D" -> List("C")),
    (x, a, y, b) => if (Set(x, y) == Set("A", "C")) a == b else a != b
  )

  /** Solve a CSP whose graph is a tree once x is removed: for each value of x, keep the values of its neighbors
    * consistent with it and solve the rest as a tree.
    */
  def cutsetConditioning[Var, Value](csp: CSP[Var, Value], x: Var): Option[Map[Var, Value]] = {
    val rest = csp.variables.filter(_ != x)
    csp.domainOf(x).iterator.flatMap { value =>
      val domains = rest.map { v =>
        (v, csp.domainOf(v).filter(y => !csp.neighborsOf(x).contains(v) || csp.constraint(x, value, v, y)))
      }.toMap
      val tree = CSP[Var, Value](rest, domains, rest.map(v => (v, csp.neighborsOf(v).filter(_ != x))).toMap, csp.constraint)
      TreeCSPSolver(tree).map(_.updated(x, value))
    }.nextOption()
  }

  object romaniaBFS extends BreadthFirstSearch[RomaniaState, RomaniaAction] {
    override implicit val sCT: ClassTag[RomaniaState]                           = sCTag
    override implicit val aCT: ClassTag[RomaniaAction]                          = aCTag
    override implicit val nCT: ClassTag[StateNode[RomaniaState, RomaniaAction]] = snCTag
  }

  /** The CSP of the authors' answer with S_{t+1} = Result(S_t, A_t) made binary: Z_t is the pair (S_t, A_t), Z_0
    * starts in the initial state and Z_{T-1} reaches a goal; NoAction is the NoOp.
    */
  def planAsCSP(problem: RomaniaRoadProblem, states: List[RomaniaState], t: Int): Option[List[RomaniaAction]] = {
    def pairs(step: Int): List[(RomaniaState, RomaniaAction)] =
      for {
        s <- states
        if step > 0 || s == problem.initialState
        a <- problem.actions(s) :+ NoAction
        if step < t - 1 || problem.isGoalState(problem.result(s, a))
      } yield (s, a)
    type Pair = (RomaniaState, RomaniaAction)
    def constraint(x: Int, a: Pair, y: Int, b: Pair): Boolean =
      if (x > y) a._1 == problem.result(b._1, b._2) else b._1 == problem.result(a._1, a._2)
    val variables = (0 until t).toList
    val csp = CSP[Int, Pair](
      variables,
      variables.map(step => (step, pairs(step))).toMap,
      variables.map(step => (step, List(step - 1, step + 1).filter(u => u >= 0 && u < t))).toMap,
      constraint
    )
    BacktrackingSearch(
      csp,
      BacktrackingSearch.firstUnassignedVariable[Int, Pair],
      BacktrackingSearch.domainOrder[Int, Pair],
      BacktrackingSearch.forwardChecking[Int, Pair]
    ).map(solution => variables.map(step => solution(step)._2))
  }
}
