package aima.core.exercises

import aima.core.search.csp.BacktrackingSearch._
import aima.core.search.csp.{
  AC3,
  AC3b,
  AC4,
  ACSearchSolver,
  ACSolver,
  BacktrackingSearch,
  CSP,
  MinConflicts,
  NaryCSP,
  TreeCSPSolver
}
import aima.core.search.problems.{Crossword, Cryptarithmetic, MapColoring, Sudoku, Zebra}
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises of chapter 6 (Constraint Satisfaction Problems) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises06Spec extends Specification {

  val colors: List[String] = List("red", "green", "blue", "yellow")

  /** All the complete assignments of the variables, by brute force. */
  def assignments[V, D](csp: CSP[V, D]): List[Map[V, D]] =
    csp.variables.foldLeft(List(Map.empty[V, D])) { (partial, variable) =>
      for { assignment <- partial; value <- csp.domainOf(variable) } yield assignment.updated(variable, value)
    }

  // 6-Constraint-Satisfaction-Problems/ex_1
  "ch06_ex1: Australia has colorings with 3 and 4 colors, none with 2, and backtracking fails only with 2" in {
    val counts = List(2, 3, 4).map { k =>
      val csp = MapColoring.australia(colors.take(k))
      (assignments(csp).count(csp.isSolution), BacktrackingSearch(csp).isDefined)
    }
    counts.map(_._1 > 0) must beEqualTo(List(false, true, true))
    counts.map(_._2) must beEqualTo(List(false, true, true))
    // 6 colorings of the mainland with 3 colors, times 3 colors of Tasmania
    counts(1)._1 must beEqualTo(18)
  }

  // 6-Constraint-Satisfaction-Problems/ex_5
  "ch06_ex5: TWO + TWO = FOUR is solved with distinct digits that satisfy the sum" in {
    val solvers = List(ACSolver.domainSplitting(Cryptarithmetic.twoTwoFour), ACSearchSolver(Cryptarithmetic.twoTwoFour))
    solvers.forall {
      case Some(s) =>
        val letters = List("T", "W", "O", "F", "U", "R").map(s)
        val two     = 100 * s("T") + 10 * s("W") + s("O")
        val four    = 1000 * s("F") + 100 * s("O") + 10 * s("U") + s("R")
        letters.distinct.size == 6 && two + two == four && s("T") != 0 && s("F") != 0
      case None => false
    } must beTrue
    // the puzzle has 7 solutions, among them 734 + 734 = 1468, as in the community answer
    val solutions = (0 to 9).toList.combinations(6).flatMap(_.permutations).collect {
      case List(t, w, o, f, u, r) if t != 0 && f != 0 && 2 * (100 * t + 10 * w + o) == 1000 * f + 100 * o + 10 * u + r =>
        100 * t + 10 * w + o
    }.toList.sorted
    solutions must beEqualTo(List(734, 765, 836, 846, 867, 928, 938))
    solvers.flatten.forall(s => solutions.contains(100 * s("T") + 10 * s("W") + s("O"))) must beTrue
  }

  // 6-Constraint-Satisfaction-Problems/ex_7
  "ch06_ex7: the Zebra puzzle has one solution: excluding any of its values leaves none" in {
    val zebra = Zebra()
    def solve(csp: CSP[String, Int]): Option[Map[String, Int]] =
      BacktrackingSearch(csp, minimumRemainingValues[String, Int], domainOrder[String, Int], forwardChecking[String, Int])
    val solution = solve(zebra)
    solution.exists(zebra.isSolution) must beTrue
    // the Japanese owns the zebra and the Norwegian drinks water, as in the community answer
    solution.map(s => List("Zebra", "Japanese", "Water", "Norwegian", "Blue").map(s)) must beSome(List(5, 5, 1, 1, 2))
    solution.toList.flatten.forall {
      case (variable, value) => solve(zebra.withDomain(variable, zebra.domainOf(variable).filterNot(_ == value))).isEmpty
    } must beTrue
  }

  /** The domains of Australia colored with R, G and B after the assignment and the revisions of SA, NT, NSW and Q
    * against their neighbors, in the order of the community answer.
    */
  def reviseInOrder(assignment: (String, String)*): Map[String, String] = {
    val start = MapColoring.australiaRegions.map(v => v -> "RGB").toMap ++ assignment
    List("SA" -> "WA", "SA" -> "V", "NT" -> "WA", "NT" -> "SA", "NSW" -> "V", "NSW" -> "SA", "Q" -> "SA", "Q" -> "NT",
      "Q" -> "NSW").foldLeft(start) {
      case (domains, (xi, xj)) => domains.updated(xi, domains(xi).filter(x => domains(xj).exists(_ != x)))
    }
  }

  // 6-Constraint-Satisfaction-Problems/ex_11
  "ch06_ex11: AC-3 detects that WA = green and V = red cannot be extended" in {
    val csp = MapColoring.australia().withDomain("WA", List("green")).withDomain("V", List("red"))
    AC3(csp) must beNone
    // as in the community answer: the revisions in the order of the answer empty Q
    reviseInOrder("WA" -> "G", "V" -> "R") must beEqualTo(
      Map("SA" -> "B", "WA" -> "G", "NT" -> "R", "Q" -> "", "NSW" -> "G", "V" -> "R", "T" -> "RGB")
    )
  }

  // 6-Constraint-Satisfaction-Problems/ex_12
  "ch06_ex12: AC-3 detects that WA = red and V = blue cannot be extended" in {
    val csp = MapColoring.australia().withDomain("WA", List("red")).withDomain("V", List("blue"))
    AC3(csp) must beNone
    // while WA = red and V = red can
    AC3(MapColoring.australia().withDomain("WA", List("red")).withDomain("V", List("red"))) must beSome
    // as in the community answer: the revisions in the order of the answer empty Q
    reviseInOrder("WA" -> "R", "V" -> "B") must beEqualTo(
      Map("SA" -> "G", "WA" -> "R", "NT" -> "B", "Q" -> "", "NSW" -> "R", "V" -> "B", "T" -> "RGB")
    )
  }

  // 6-Constraint-Satisfaction-Problems/ex_14
  "ch06_ex14: AC-4 prunes the same domains as AC-3 and AC-3b on random binary CSPs" in {
    val random = new Random(14L)
    val variables = List("A", "B", "C", "D", "E")
    List.fill(30) {
      val pairs = variables.zipWithIndex
        .flatMap { case (x, i) => variables.drop(i + 1).map(y => (x, y)) }
        .filter(_ => random.nextDouble() < 0.6)
      val allowed = pairs.map { pair =>
        pair -> (for { a <- 0 to 3; b <- 0 to 3 } yield (a, b)).filter(_ => random.nextDouble() < 0.5).toSet
      }.toMap
      val csp = CSP[String, Int](
        variables,
        variables.map(v => v -> (0 to 3).toList).toMap,
        variables.map(v => v -> pairs.collect { case (`v`, y) => y; case (x, `v`) => x }).toMap,
        (x, a, y, b) =>
          allowed.get((x, y)).map(_.contains((a, b))).orElse(allowed.get((y, x)).map(_.contains((b, a)))).getOrElse(true)
      )
      val ac3 = AC3(csp).map(_.domains)
      ac3 == AC3b(csp).map(_.domains) && ac3 == AC4(csp).map(_.domains)
    }.forall(identity) must beTrue
  }

  // 6-Constraint-Satisfaction-Problems/ex_16
  "ch06_ex16: min-conflicts on the easy Sudoku keeps the given cells and returns no conflicts if it succeeds" in {
    val sudoku = Sudoku(Sudoku.easy1)
    val given = Sudoku.easy1.toList.filter(c => c == '.' || c.isDigit).zipWithIndex.collect {
      case (c, cell) if c.isDigit => cell -> c.asDigit
    }
    MinConflicts(sudoku, 2000, new Random(16L)).forall { assignment =>
      sudoku.isSolution(assignment) && given.forall { case (cell, digit) => assignment(cell) == digit }
    } must beTrue
  }

  import Exercises06Partial._

  // 6-Constraint-Satisfaction-Problems/ex_2
  "ch06_ex2: k knights fit on the board exactly up to the bound found by brute force" in {
    List(3, 4).forall { n =>
      val best = (0 until (1 << (n * n))).iterator.map { mask =>
        val set = (0 until n * n).filter(s => (mask & (1 << s)) != 0)
        if (set.forall(a => set.forall(b => !knightAttacks(n, a, b)))) set.size else 0
      }.max
      val fits    = BacktrackingSearch(knights(n, best), firstUnassignedVariable[Int, Int], domainOrder[Int, Int], forwardChecking[Int, Int])
      val tooMany = BacktrackingSearch(knights(n, best + 1), firstUnassignedVariable[Int, Int], domainOrder[Int, Int], forwardChecking[Int, Int])
      fits.exists(knights(n, best).isSolution) && tooMany.isEmpty
    } must beTrue
    // ceil(n^2 / 2) for n >= 3, and all 4 squares for n = 2, as in the community answer
    def most(n: Int): Int = (0 until (1 << (n * n))).iterator.map { mask =>
      val set = (0 until n * n).filter(s => (mask & (1 << s)) != 0)
      if (set.forall(a => set.forall(b => !knightAttacks(n, a, b)))) set.size else 0
    }.max
    List(2, 3, 4).map(most) must beEqualTo(List(4, 5, 8))
  }

  // 6-Constraint-Satisfaction-Problems/ex_3
  "ch06_ex3: crosswords are filled with words that agree where they cross, at the word and at the letter level" in {
    val words  = binarize(Crossword.wordCrossword)
    val filled = BacktrackingSearch(words, minimumRemainingValues[String, String], domainOrder[String, String], forwardChecking[String, String])
    filled.exists(Crossword.wordCrossword.isSolution) must beTrue
    val grid = Crossword(Crossword.crossword1, Crossword.words1)
    ACSolver.domainSplitting(grid).exists(grid.isSolution) must beTrue
    grid.constraints.size must beGreaterThanOrEqualTo(4)
  }

  // 6-Constraint-Satisfaction-Problems/ex_4
  "ch06_ex4: floor planning, class scheduling and Hamiltonian tours as CSPs" in {
    def solve[V, D](csp: CSP[V, D]): Option[Map[V, D]] =
      BacktrackingSearch(csp, minimumRemainingValues[V, D], domainOrder[V, D], forwardChecking[V, D])
    val house = floorPlan(4, 3, List((2, 2), (2, 2), (4, 1)))
    solve(house).exists(house.isSolution) must beTrue
    solve(floorPlan(3, 3, List((2, 2), (2, 2)))) must beNone
    val week = schedule(List("P1", "P1", "P2", "P2", "P3"), List(9, 10), List("r1", "r2", "r3"))
    solve(week).exists(week.isSolution) must beTrue
    BacktrackingSearch(schedule(List("P1", "P1", "P1"), List(9, 10), List("r1", "r2"))) must beNone
    val ring = hamiltonian(Map("A" -> List("B", "E"), "B" -> List("C", "D"), "C" -> List("D"), "D" -> List("E")))
    solve(ring).exists(ring.isSolution) must beTrue
    BacktrackingSearch(hamiltonian(Map("A" -> List("B", "C", "D"), "B" -> List("C")))) must beNone
  }

  // 6-Constraint-Satisfaction-Problems/ex_6
  "ch06_ex6: the binary encoding of A + B = C with an auxiliary variable has the same solutions" in {
    val digits   = List(0, 1, 2, 3)
    val expected = for { a <- digits; b <- digits; c <- digits if a + b == c } yield List(a, b, c)
    val solutions = allSolutions(sumAsBinary(digits)).map(s => List("A", "B", "C").map(v => s(v).head))
    solutions.sortBy(_.mkString) must beEqualTo(expected.sortBy(_.mkString))
    expected.size must beEqualTo(10)
  }

  // 6-Constraint-Satisfaction-Problems/ex_8
  "ch06_ex8: conflict-directed backjumping colors the graph with no more assignments than backtracking" in {
    val borders = List("A1" -> "A2", "A1" -> "H", "A2" -> "A3", "A2" -> "H", "A3" -> "A4", "A3" -> "H", "A4" -> "H",
      "H" -> "T", "T" -> "F1", "T" -> "F2")
    val order   = List("A1", "H", "A4", "F1", "A2", "F2", "A3", "T")
    val csp     = MapColoring(order, borders, List("R", "G", "B"))
    val (jumped, jumpCount)  = backjumping(csp, order)
    val (tracked, backCount) = chronological(csp, order)
    jumped.exists(csp.isSolution) must beTrue
    tracked.exists(csp.isSolution) must beTrue
    jumpCount must beLessThanOrEqualTo(backCount)
    backjumping(MapColoring(order, borders, List("R", "G")), order)._1 must beNone
  }

  // 6-Constraint-Satisfaction-Problems/ex_10
  "ch06_ex10: on random planar maps every solver finds a 4-coloring, and the complete ones agree on 3 colors" in {
    val random = new Random(10L)
    List.fill(4)(randomPlanarMap(10, random)).forall { borders =>
      val regions = (0 until 10).toList.map(i => s"R$i")
      def make(k: Int) = MapColoring(regions, borders, List("R", "G", "B", "Y").take(k))
      val four = make(4)
      val solvers: List[CSP[String, String] => Option[Map[String, String]]] = List(
        c => MinConflicts(c, 10000, random),
        c => BacktrackingSearch(c),
        c => BacktrackingSearch(c, firstUnassignedVariable[String, String], domainOrder[String, String], forwardChecking[String, String]),
        c => BacktrackingSearch(c, firstUnassignedVariable[String, String], domainOrder[String, String], maintainingArcConsistency[String, String])
      )
      val three = solvers.drop(1).map(s => s(make(3)).isDefined)
      solvers.forall(s => s(four).exists(four.isSolution)) && three.distinct.size == 1
    } must beTrue
  }

  // 6-Constraint-Satisfaction-Problems/ex_15
  "ch06_ex15: the tree-CSP solver needs the arc consistency from the leaves up, which root to leaf lacks" in {
    val chain = CSP[String, Int](
      List("A", "B", "C"),
      Map("A" -> List(1, 2), "B" -> List(1, 2), "C" -> List(2)),
      Map("A" -> List("B"), "B" -> List("A", "C"), "C" -> List("B")),
      (_, a, _, b) => a != b
    )
    TreeCSPSolver(chain).exists(chain.isSolution) must beTrue
    // the first value consistent with the variables before, without looking ahead
    val naive = chain.variables.foldLeft(Option(Map.empty[String, Int])) { (acc, v) =>
      acc.flatMap(a => chain.domainOf(v).find(x => chain.isConsistent(v, x, a)).map(x => a.updated(v, x)))
    }
    naive must beNone
    // as in the community answer, on the chain with A in {2, 1}, B in {1, 2} and C = 1
    val mirror = CSP[String, Int](
      List("A", "B", "C"),
      Map("A" -> List(2, 1), "B" -> List(1, 2), "C" -> List(1)),
      Map("A" -> List("B"), "B" -> List("A", "C"), "C" -> List("B")),
      (_, a, _, b) => a != b
    )
    TreeCSPSolver(mirror) must beSome(Map("A" -> 1, "B" -> 2, "C" -> 1))
  }

  // 6-Constraint-Satisfaction-Problems/ex_19
  "ch06_ex19: a minimal cycle cutset leaves a forest, and cutset conditioning solves Australia" in {
    val graphs = List(
      MapColoring.australiaBorders,
      List("A" -> "B", "B" -> "C", "C" -> "D", "D" -> "E", "E" -> "A"),
      List("A" -> "B", "A" -> "C", "A" -> "D", "B" -> "C", "B" -> "D", "C" -> "D"),
      List("A" -> "B", "A" -> "C", "B" -> "C", "C" -> "D", "C" -> "E", "D" -> "E"),
      List("A" -> "B", "B" -> "C")
    )
    graphs.forall { edges =>
      val vertices = edges.flatMap(e => List(e._1, e._2)).distinct
      val cut      = cycleCutset(vertices, edges)
      val minimum = (0 until (1 << vertices.size)).map(mask => vertices.indices.filter(i => (mask & (1 << i)) != 0).map(vertices).toSet)
        .filter(s => isForest(vertices, edges, s))
        .map(_.size)
        .min
      isForest(vertices, edges, cut) && cut.size == minimum
    } must beTrue
    cycleCutset(MapColoring.australiaRegions, MapColoring.australiaBorders) must beEqualTo(Set("SA"))
    // as in the community answer: Australia, the complete graph of 5 vertices and two triangles
    val complete  = for { i <- (0 until 5).toList; j <- (i + 1 until 5).toList } yield (i.toString, j.toString)
    val triangles = List("0" -> "1", "1" -> "2", "2" -> "0", "3" -> "4", "4" -> "5", "5" -> "3")
    List(MapColoring.australiaBorders, complete, triangles).map { edges =>
      cycleCutset(edges.flatMap(e => List(e._1, e._2)).distinct, edges).size
    } must beEqualTo(List(1, 3, 2))
    // SA red: the rest, without red, is a forest that the tree solver colors
    val rest     = MapColoring.australiaWithoutSA(List("green", "blue"))
    val coloring = TreeCSPSolver(rest).map(_ + ("SA" -> "red"))
    coloring.exists(MapColoring.australia().isSolution) must beTrue
  }

  // 6-Constraint-Satisfaction-Problems/ex_20
  "ch06_ex20: domino tilings with the squares as variables, and the tree of a row of six squares" in {
    def solve(csp: CSP[(Int, Int), (Int, Int)]) =
      BacktrackingSearch(csp, minimumRemainingValues[(Int, Int), (Int, Int)], domainOrder[(Int, Int), (Int, Int)],
        forwardChecking[(Int, Int), (Int, Int)])
    val twoByFive = tiling(board(2, 5, Set.empty))
    val tiled     = solve(twoByFive)
    tiled.exists(twoByFive.isSolution) must beTrue
    tiled.exists(t => t.forall { case (s, partner) => t(partner) == s }) must beTrue
    solve(tiling(board(4, 4, Set((0, 0), (3, 3))))) must beNone
    val row = tiling(board(1, 6, Set.empty))
    isForest(row.variables, row.arcs, Set.empty) must beTrue
    TreeCSPSolver(row).exists(row.isSolution) must beTrue
    allSolutions(twoByFive).size must beEqualTo(8) // as in the community answer
    // as in the community answer: the only tiling of the row of 6 squares
    allSolutions(row) must beEqualTo(TreeCSPSolver(row).toList)
    TreeCSPSolver(row) must beSome((0 until 6).map(c => (0, c) -> ((0, if (c % 2 == 0) c + 1 else c - 1))).toMap)
    val small = tiling(board(2, 3, Set.empty))
    isForest(small.variables, small.arcs, Set.empty) must beFalse
  }
}

/** The CSP formulations and the algorithms of the exercises of chapter 6 that the library does not have. */
object Exercises06Partial {

  /** A binary CSP from the domains and the constraints between pairs of variables (true where there is none). */
  def binaryCsp[V, D](domains: List[(V, List[D])], constraints: List[(V, V, (D, D) => Boolean)]): CSP[V, D] = {
    val variables = domains.map(_._1)
    val neighbors = variables.map { v =>
      v -> constraints.collect { case (x, y, _) if x == v => y; case (x, y, _) if y == v => x }.distinct
    }.toMap
    val table = constraints.flatMap { case (x, y, c) => List((x, y) -> c, (y, x) -> ((b: D, a: D) => c(a, b))) }.toMap
    CSP[V, D](variables, domains.toMap, neighbors, (x, a, y, b) => table.get((x, y)).forall(c => c(a, b)))
  }

  def knightAttacks(n: Int, a: Int, b: Int): Boolean = {
    val (dr, dc) = (math.abs(a / n - b / n), math.abs(a % n - b % n))
    (dr == 1 && dc == 2) || (dr == 2 && dc == 1)
  }

  /** k knights on the squares of an n x n board, in increasing order of square, no two attacking. */
  def knights(n: Int, k: Int): CSP[Int, Int] =
    binaryCsp(
      (0 until k).toList.map(i => i -> (0 until n * n).toList),
      for { i <- (0 until k).toList; j <- (i + 1 until k).toList } yield
        (i, j, (a: Int, b: Int) => a < b && !knightAttacks(n, a, b))
    )

  /** The binary CSP of an n-ary CSP whose constraints have two variables each. */
  def binarize[V, D](csp: NaryCSP[V, D]): CSP[V, D] =
    binaryCsp(
      csp.variables.map(v => v -> csp.domainOf(v)),
      csp.constraints.collect {
        case c if c.scope.size == 2 =>
          val List(x, y) = c.scope
          (x, y, (a: D, b: D) => c.holds(Map(x -> a, y -> b)))
      }
    )

  /** Rooms w x h placed by their corner on a W x H plot without overlapping. */
  def floorPlan(width: Int, height: Int, rooms: List[(Int, Int)]): CSP[String, (Int, Int)] = {
    val corners = rooms.map { case (w, h) => for { x <- (0 to width - w).toList; y <- (0 to height - h).toList } yield (x, y) }
    binaryCsp(
      rooms.indices.toList.map(i => s"R$i" -> corners(i)),
      for { i <- rooms.indices.toList; j <- rooms.indices.toList if i < j } yield {
        val ((w1, h1), (w2, h2)) = (rooms(i), rooms(j))
        (s"R$i", s"R$j", (p: (Int, Int), q: (Int, Int)) =>
          p._1 + w1 <= q._1 || q._1 + w2 <= p._1 || p._2 + h1 <= q._2 || q._2 + h2 <= p._2)
      }
    )
  }

  /** Classes taught by the given teachers get a (time, room): one class per slot, a teacher one class at a time. */
  def schedule(teachers: List[String], times: List[Int], rooms: List[String]): CSP[String, (Int, String)] = {
    val slots = for { t <- times; r <- rooms } yield (t, r)
    binaryCsp(
      teachers.indices.toList.map(i => s"C$i" -> slots),
      for { i <- teachers.indices.toList; j <- teachers.indices.toList if i < j } yield
        (s"C$i", s"C$j", (a: (Int, String), b: (Int, String)) => a != b && (teachers(i) != teachers(j) || a._1 != b._1))
    )
  }

  /** A Hamiltonian tour: position i of the tour holds a city, and consecutive positions are joined by a road. */
  def hamiltonian(roads: Map[String, List[String]]): CSP[String, String] = {
    val neighbors = (roads.toList.flatMap { case (a, bs) => bs.flatMap(b => List(a -> b, b -> a)) }).groupMap(_._1)(_._2)
    val cities    = neighbors.keys.toList.sorted
    val n         = cities.size
    binaryCsp(
      cities.indices.toList.map(i => s"P$i" -> (if (i == 0) List(cities.head) else cities)),
      for { i <- (0 until n).toList; j <- (0 until n).toList if i < j } yield {
        val consecutive = j == i + 1 || (i == 0 && j == n - 1)
        (s"P$i", s"P$j", (a: String, b: String) => a != b && (!consecutive || neighbors(a).contains(b)))
      }
    )
  }

  /** A + B = C as a binary CSP: an auxiliary variable U takes the triples that satisfy it, and each of A, B and C
    * must equal its component of U; every value is a list, a single digit for A, B and C.
    */
  def sumAsBinary(digits: List[Int]): CSP[String, List[Int]] = {
    val triples = for { a <- digits; b <- digits; c <- digits if a + b == c } yield List(a, b, c)
    binaryCsp(
      List("A", "B", "C").map(v => v -> digits.map(List(_))) :+ ("U" -> triples),
      List("A", "B", "C").zipWithIndex.map { case (v, i) => (v, "U", (x: List[Int], u: List[Int]) => u(i) == x.head) }
    )
  }

  /** All the solutions, by backtracking over the variables in order. */
  def allSolutions[V, D](csp: CSP[V, D]): List[Map[V, D]] =
    csp.variables.foldLeft(List(Map.empty[V, D])) { (partial, v) =>
      for { a <- partial; x <- csp.domainOf(v) if csp.isConsistent(v, x, a) } yield a.updated(v, x)
    }

  /** Chronological backtracking in the given order: the solution and the number of assignments tried. */
  def chronological[V, D](csp: CSP[V, D], order: List[V]): (Option[Map[V, D]], Int) = {
    var count = 0
    def backtrack(rest: List[V], a: Map[V, D]): Option[Map[V, D]] = rest match {
      case Nil => Some(a)
      case v :: tail =>
        csp.domainOf(v).iterator.filter(x => csp.isConsistent(v, x, a)).map { x =>
          count += 1
          backtrack(tail, a.updated(v, x))
        }.collectFirst { case Some(s) => s }
    }
    val result = backtrack(order, Map.empty)
    (result, count)
  }

  /** Conflict-directed backjumping (section 6.3.3) in the given order: the solution and the number of assignments
    * tried. A failure returns the conflict set of the variable, and the search jumps back to the latest variable in
    * it, passing the rest of the set up.
    */
  def backjumping[V, D](csp: CSP[V, D], order: List[V]): (Option[Map[V, D]], Int) = {
    var count = 0
    def search(depth: Int, a: Map[V, D]): Either[Set[V], Map[V, D]] =
      if (depth == order.size) Right(a)
      else {
        val v = order(depth)
        @scala.annotation.tailrec
        def tryValues(values: List[D], conflicts: Set[V]): Either[Set[V], Map[V, D]] = values match {
          case Nil => Left(conflicts)
          case x :: rest =>
            val clashing = csp.neighborsOf(v).filter(n => a.get(n).exists(y => !csp.constraint(v, x, n, y)))
            if (clashing.nonEmpty) tryValues(rest, conflicts ++ clashing)
            else {
              count += 1
              search(depth + 1, a.updated(v, x)) match {
                case Right(solution) => Right(solution)
                case Left(set) if set.contains(v) => tryValues(rest, conflicts ++ (set - v))
                case Left(set)                    => Left(set)
              }
            }
        }
        tryValues(csp.domainOf(v), Set.empty)
      }
    val result = search(0, Map.empty).toOption
    (result, count)
  }

  /** A random planar map of n regions: points in the unit square, joined one at a time to their nearest point not
    * joined yet by a segment that crosses no other, until no join is possible.
    */
  def randomPlanarMap(n: Int, random: Random): List[(String, String)] = {
    val points = Vector.fill(n)((random.nextDouble(), random.nextDouble()))
    def orientation(p: (Double, Double), q: (Double, Double), r: (Double, Double)): Double =
      math.signum((q._1 - p._1) * (r._2 - p._2) - (q._2 - p._2) * (r._1 - p._1))
    def cross(e: (Int, Int), f: (Int, Int)): Boolean = {
      val (a, b) = e
      val (c, d) = f
      !(a == c || a == d || b == c || b == d) && {
        val (pa, pb, pc, pd) = (points(a), points(b), points(c), points(d))
        orientation(pa, pb, pc) != orientation(pa, pb, pd) && orientation(pc, pd, pa) != orientation(pc, pd, pb)
      }
    }
    def distance(x: Int, y: Int): Double = math.hypot(points(x)._1 - points(y)._1, points(x)._2 - points(y)._2)
    @scala.annotation.tailrec
    def grow(edges: List[(Int, Int)]): List[(Int, Int)] = {
      def joined(a: Int, b: Int): Boolean = edges.exists(e => e == ((a, b)) || e == ((b, a)))
      def candidate(x: Int): Option[Int] =
        (0 until n).filter(y => y != x && !joined(x, y) && !edges.exists(cross(_, (x, y)))).sortBy(distance(x, _)).headOption
      val open = (0 until n).filter(candidate(_).isDefined)
      if (open.isEmpty) edges
      else {
        val x = open(random.nextInt(open.size))
        grow((x, candidate(x).get) :: edges)
      }
    }
    grow(Nil).map { case (a, b) => (s"R$a", s"R$b") }
  }

  /** Whether the graph is a forest once the removed vertices are taken away. */
  def isForest[V](vertices: List[V], edges: List[(V, V)], removed: Set[V]): Boolean = {
    val kept      = vertices.filterNot(removed.contains)
    val keptEdges = edges.filter { case (a, b) => !removed.contains(a) && !removed.contains(b) }
      .map { case (a, b) => Set(a, b) }.distinct
    // a forest has as many edges as vertices minus components
    val components = kept.foldLeft((Set.empty[V], 0)) {
      case ((seen, count), v) if seen.contains(v) => (seen, count)
      case ((seen, count), v) =>
        @scala.annotation.tailrec
        def reach(frontier: List[V], acc: Set[V]): Set[V] = frontier match {
          case Nil => acc
          case u :: rest =>
            val next = keptEdges.collect { case e if e.contains(u) => (e - u).head }.filterNot(acc.contains)
            reach(rest ++ next, acc ++ next)
        }
        (seen ++ reach(List(v), Set(v)), count + 1)
    }._2
    keptEdges.size == kept.size - components
  }

  /** A minimal cycle cutset: the vertices on no cycle (peeled off by degree at most 1) are left out, then the
    * subsets of the others are tried by increasing size.
    */
  def cycleCutset[V](vertices: List[V], edges: List[(V, V)]): Set[V] = {
    @scala.annotation.tailrec
    def peel(core: Set[V]): Set[V] = {
      val degree = core.map(v => v -> edges.count { case (a, b) => (a == v && core.contains(b)) || (b == v && core.contains(a)) }).toMap
      val leaves = core.filter(degree(_) <= 1)
      if (leaves.isEmpty) core else peel(core -- leaves)
    }
    val core = peel(vertices.toSet).toList
    (0 to core.size).iterator
      .flatMap(k => core.combinations(k).map(_.toSet))
      .find(s => isForest(vertices, edges, s))
      .getOrElse(core.toSet)
  }

  def board(rows: Int, cols: Int, missing: Set[(Int, Int)]): List[(Int, Int)] =
    for { r <- (0 until rows).toList; c <- (0 until cols).toList if !missing.contains((r, c)) } yield (r, c)

  /** Domino tiling with the squares as variables: the value of a square is the square its domino also covers, and
    * two adjacent squares agree on whether they share a domino.
    */
  def tiling(squares: List[(Int, Int)]): CSP[(Int, Int), (Int, Int)] = {
    val set = squares.toSet
    val adjacent = squares.map {
      case (r, c) => (r, c) -> List((r + 1, c), (r - 1, c), (r, c + 1), (r, c - 1)).filter(set.contains)
    }.toMap
    CSP[(Int, Int), (Int, Int)](squares, adjacent, adjacent, (x, a, y, b) => (a == y) == (b == x))
  }
}
