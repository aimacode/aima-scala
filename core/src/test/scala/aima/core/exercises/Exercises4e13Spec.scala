package aima.core.exercises

import aima.core.exercises.Exercises4e12Spec.{
  boolNet,
  cond,
  cpt0,
  cpt1,
  ev,
  events,
  independentGiven,
  isClose,
  jointOf,
  letters,
  prob,
  round4,
  v
}
import aima.core.logic.propositional.{Not, Sentence, Symbol => Atom}
import aima.core.probability._
import aima.core.probability.decision.DecisionNetwork
import aima.core.search.{CostNode, Problem}
import aima.core.search.uninformed.UniformCostSearch
import org.specs2.mutable.Specification

import scala.annotation.tailrec
import scala.math.Ordering.Double.TotalOrdering
import scala.reflect.{ClassTag, classTag}
import scala.util.Random

/**
 * Tests of the exercises new in the 4th edition, chapter 13 (Probabilistic Reasoning), of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises4e13Spec extends Specification {
  import Exercises4e13Spec._

  // 4e/13/DAGS
  "ch4e13_ex2: the graphs that can represent a distribution, by d-separation and by fitting their CPTs" in {
    val random = new Random(2L)
    List("C->B C->A B->A", "A->B B->C").forall { edges =>
      val h = dag(edges, random = random)
      val p = jointOf(h)
      val byDSeparation = dags.collect { case (g, s) if canRepresent(dag(s, "A B C"), h) => g }.toSet
      // d-separation and fitting the CPTs of the graph to a generic P agree
      byDSeparation == dags.collect { case (g, s) if fits(dag(s, "A B C"), p) => g }.toSet
    } must beTrue
  }

  // 4e/13/ABDE
  "ch4e13_ex3: the minimal networks of P(A, B, D, E), of the net given A, and of the net given D and E" in {
    val random = new Random(3L)
    val n      = dag("A->C B->C C->D C->E", random = random)
    val p      = jointOf(n)
    // (a) P(A, B, D, E), (b) given A = a, (c) given D = d, E = e: the nets of the authors' answer represent it and
    // no edge can be removed
    val marginal = dag("A->D A->E B->D B->E D->E")
    minimal(marginal, g => canRepresent(g, n, letters("ABDE"))) must beTrue
    val abde = letters("ABDE").map(v)
    val q    = JointDistribution[Boolean](abde, events(abde).map(e => (abde.map(e), prob(p, e))).toMap)
    fits(marginal, q) must beTrue
    minimal(dag("B->C C->D C->E"), g => canRepresent(g, n, letters("BCDE"), List("A"))) must beTrue
    minimal(dag("A->B A->C B->C"), g => canRepresent(g, n, letters("ABC"), List("D", "E"))) must beTrue
  }

  // 4e/13/RMVE
  "ch4e13_ex4: the fewest edges to remove so that the independences hold" in {
    val random = new Random(4L)
    rmve.forall {
      case (edges, relations) =>
        val nodes = nodesOf(edges)
        removals(edges, relations).forall { cut =>
          val p = jointOf(dag(without(edges, cut), nodes, random))
          // the relations hold in the numbers too
          relations.forall { case (x, y, z) => independentGiven(p, v(x), v(y), letters(z).map(v)) } &&
          // and no smaller cut would do
          cut.forall { c =>
            !relations.forall { case (x, y, z) => dsep(dag(without(edges, cut - c), nodes), x, y, letters(z)) }
          }
        }
    } must beTrue
  }

  // 4e/13/REVB
  "ch4e13_ex5: the fewest arrows to add to the reversed network so that it represents the original one" in {
    val pairs = List(
      ("A->B", "A B C", "B->A"),
      ("A->B C->B", "A B C", "B->A B->C A->C"),
      ("D->A B->D B->E B->C", "A B C D E", "A->D D->B E->B C->B D->C D->E E->C")
    )
    pairs.forall {
      case (original, nodes, answer) =>
        // the nets of the authors' answer can represent the original, with the fewest arrows
        canRepresent(dag(answer, nodes), dag(original, nodes)) &&
        fewestArrows(original, nodes) == edgeList(answer).size - edgeList(original).size
    } must beTrue
  }

  // 4e/13/MINB
  "ch4e13_ex6: the structures with the fewest arrows that meet the constraints of independence" in {
    val random = new Random(6L)
    val parts = List(
      ("A B C", List(("A", "B", "")), List(("A", "B", "C"))),
      ("A B C D", List(("A", "D", "C"), ("A", "B", ""), ("B", "C", "")), List(("A", "B", "D"))),
      ("A B C D", List(("A", "B", ""), ("C", "D", "AB")), List(("C", "D", "A"), ("C", "D", "B")))
    )
    parts.forall {
      case (nodes, holding, failing) =>
        val good   = allDags(nodes).filter(e => satisfies(dag(e, nodes), holding, failing))
        val fewest = good.filter(e => edgeList(e).size == good.headOption.fold(0)(f => edgeList(f).size))
        // each structure with the fewest arrows meets the constraints in the numbers too
        fewest.forall { edges =>
          val p = jointOf(dag(edges, nodes, random))
          holding.forall { case (x, y, z) => independentGiven(p, v(x), v(y), letters(z).map(v)) } &&
          !failing.exists { case (x, y, z) => independentGiven(p, v(x), v(y), letters(z).map(v)) }
        }
    } must beTrue
  }

  // 4e/13/BFSH
  "ch4e13_ex7: when naive Bayes gives the true posterior of F, and when it cannot" in {
    val random = new Random(7L)
    val first  = dag("F->W F->C W->R", random = random)
    val second = dag("F->A F->B A->W B->R B->C", random = random)
    // (a) the naive Bayes assumption fails, but P(F | W, C, R) = P(F | W, C), so naive Bayes with a flat P(R | F)
    // gives the true posterior, as in the authors' answer
    dsep(first, "W", "R", List("F")) must beFalse
    dsep(first, "F", "R", List("W", "C")) must beTrue
    val p   = jointOf(first)
    val wcr = events(letters("WCR").map(v))
    wcr.forall { e =>
      close(EnumerationAsk(v("F"), e, first)(true), naiveBayesPosterior(p, "F", letters("WCR"), e, List("R")))
    } must beTrue
    // (b) R and C are dependent given F, and naive Bayes cannot represent the posterior
    dsep(second, "R", "C", List("F")) must beFalse
    val full = jointOf(second)
    val fwcr = letters("FWCR").map(v)
    val q    = JointDistribution[Boolean](fwcr, events(fwcr).map(e => (fwcr.map(e), prob(full, e))).toMap)
    wcr.exists { e =>
      List(Nil, List("W"), List("C"), List("R")).exists { flat =>
        !close(EnumerationAsk(v("F"), e, second)(true), naiveBayesPosterior(q, "F", letters("WCR"), e, flat))
      }
    } must beTrue
  }

  // 4e/13/MRBL
  "ch4e13_ex8: given its Markov blanket, Y is independent of the other variables" in {
    val random  = new Random(8L)
    val edges   = "A->B A->Y Y->C B->C Y->D E->D D->F C->G"
    val bn      = dag(edges, random = random)
    val blanket = bn.markovBlanket(v("Y")).toList.sortBy(_.name)
    val others  = bn.variables.filter(x => x != v("Y") && !blanket.contains(x))
    // without Y, its children's CPTs (now given fewer parents) reset at random
    val kept = bn.nodes.collect { case n if n.variable != v("Y") && !n.parents.contains(v("Y")) => (n.variable.name, n.cpt) }.toMap
    val reduced = dag(edgeList(edges).filterNot(_.contains("Y")).mkString(" "), "Y", random, kept)
    events(blanket).forall { mb =>
      others.forall(x => close(EnumerationAsk(x, mb, bn)(true), EnumerationAsk(x, mb, reduced)(true)))
    } must beTrue
  }

  // 4e/13/BNCI
  "ch4e13_ex10: d-separation and the numbers of a generic network agree" in {
    val bn = dag("A->B A->C B->D B->F C->D D->E", random = new Random(10L))
    val p  = jointOf(bn)
    List(("A", "E", ""), ("B", "C", "A"), ("F", "C", "A"), ("B", "C", "AE")).forall {
      case (x, y, z) => dsep(bn, x, y, letters(z)) == independentGiven(p, v(x), v(y), letters(z).map(v))
    } must beTrue
  }

  // 4e/13/CIBN
  "ch4e13_ex11: the conditional independences that the network guarantees" in {
    val bn = dag("A->B A->C B->D C->D C->F D->F D->E E->G F->H", random = new Random(11L))
    val queries = List(("B", "C", ""), ("B", "C", "G"), ("B", "C", "H"), ("A", "D", "G"), ("A", "D", "H"),
      ("B", "C", "AF"), ("F", "B", "DA"), ("F", "B", "DC"))
    // only (viii) is guaranteed, the rest undetermined, as in the authors' answer
    queries.map { case (x, y, z) => dsep(bn, x, y, letters(z)) } must_== List.fill(7)(false) :+ true
  }

  // 4e/13/TFBN
  "ch4e13_ex12: d-separation agrees with variable elimination on a generic network" in {
    val bn = dag("A->D A->E B->D B->E B->F C->E C->F D->G D->H E->G E->H E->K F->H F->K", random = new Random(12L))
    val queries = List(("A", "C", ""), ("A", "C", "E"), ("A", "C", "G"), ("A", "K", ""), ("A", "G", "DEF"),
      ("A", "B", "DEF"), ("A", "C", "DFK"), ("A", "G", "D"))
    queries.forall {
      case (x, y, z) =>
        val same = events(letters(z).map(v)).map { e =>
          close(EliminationAsk(v(x), e.updated(v(y), true), bn)(true), EliminationAsk(v(x), e.updated(v(y), false), bn)(true))
        }
        if (dsep(bn, x, y, letters(z))) same.forall(identity) else same.exists(!_)
    } must beTrue
  }

  // 4e/13/BNNT
  "ch4e13_ex13: the factorizations of the joint of X -> Y -> Z" in {
    val p = jointOf(dag("X->Y Y->Z", random = new Random(13L)))
    def cp(event: String, condition: String = ""): Event[Boolean] => Double =
      e => cond(p, restrict(e, letters(event)), restrict(e, letters(condition)))
    def times(fs: (Event[Boolean] => Double)*): Event[Boolean] => Double = e => fs.map(_(e)).product
    val factorizations = List(
      times(cp("X"), cp("Y", "X"), cp("Z", "XY")),
      times(cp("X"), cp("Y", "X"), cp("Z", "Y")),
      times(cp("X"), cp("Y", "Z"), cp("Z", "X")),
      times(cp("Z"), cp("Y", "Z"), cp("X", "YZ")),
      times(cp("Z"), cp("Y", "Z"), cp("X", "Y"))
    )
    // (i), (ii), (iv), (v) true and (iii) false, as in the authors' answer
    factorizations.map(f => events(p.variables).forall(e => close(f(e), prob(p, e)))) must_== List(true, true, false, true, true)
  }

  // 4e/13/PRRV
  "ch4e13_ex14: the network B <- A -> C with the conditionals of P" in {
    val random = new Random(14L)
    val p      = jointOf(dag("A->B A->C B->C", random = random))
    def givenA(joint: JointDistribution[Boolean], x: String, a: Boolean): Double =
      prob(joint, ev("A" -> a, x -> true)) / prob(joint, ev("A" -> a))
    def makeQ(joint: JointDistribution[Boolean]): BayesNet[Boolean] =
      boolNet(List(("A", Nil, cpt0(prob(joint, ev("A" -> true)))),
        ("B", List("A"), cpt1(givenA(joint, "B", true), givenA(joint, "B", false))),
        ("C", List("A"), cpt1(givenA(joint, "C", true), givenA(joint, "C", false)))))
    // Q is the net B <- A -> C with the conditionals of P, and it gives them back
    val q = makeQ(p)
    List(true, false).forall { a =>
      close(EnumerationAsk(v("B"), ev("A" -> a), q)(true), givenA(p, "B", a)) &&
      close(EnumerationAsk(v("C"), ev("A" -> a), q)(true), givenA(p, "C", a))
    } must beTrue
    independentGiven(jointOf(q), v("B"), v("C"), List(v("A"))) must beTrue
    // when B and C are independent given A in P as well, Q is P
    val p2 = jointOf(dag("A->B A->C", random = random))
    val q2 = jointOf(makeQ(p2))
    events(p2.variables).forall(e => close(prob(q2, e), prob(p2, e))) must beTrue
  }

  // 4e/13/CDBV
  "ch4e13_ex15: the networks that can represent a joint consistent with the tables, and the minimal ones" in {
    // a joint consistent with the tables (1 is True): P(W) = .6 whatever X, and P(W | Z) fixes P(Z = 0) = 2/3
    val bn = boolNet(List(("X", Nil, cpt0(0.25)), ("Y", List("X"), cpt1(0.9, 0.7)), ("Z", Nil, cpt0(1.0 / 3)),
      ("W", List("Z"), cpt1(0.2, 0.8))))
    List(true, false).forall(x => close(EnumerationAsk(v("W"), ev("X" -> x), bn)(true), 0.6)) must beTrue
    List((false, 0.8), (true, 0.2)).forall { case (z, w) => close(EnumerationAsk(v("W"), ev("Z" -> z), bn)(true), w) } must beTrue
    val p = jointOf(bn)
    // W is independent of X, and the dependences X-Y and W-Z are what a net must keep
    independentGiven(p, v("W"), v("X"), Nil) must beTrue
    independentGiven(p, v("X"), v("Y"), Nil) must beFalse
    independentGiven(p, v("W"), v("Z"), Nil) must beFalse
    def keeps(g: BayesNet[Boolean]): Boolean = !dsep(g, "X", "Y") && !dsep(g, "W", "Z")
    // 4, 5, 6 can represent it, and 5, 6 are minimal, as in the authors' answer
    cdbv.collect { case (g, s) if keeps(dag(s, "W X Y Z")) => g } must_== List(4, 5, 6)
    cdbv.collect { case (g, s) if minimal(dag(s, "W X Y Z"), keeps) => g } must_== List(5, 6)
  }

  // 4e/13/ABCE
  "ch4e13_ex16: the labelings of the figure that satisfy the four assertions" in {
    // the figure: centre -> top right, centre -> bottom left, top right -> top left, top right -> D, D -> bottom left,
    // bottom left -> top left
    val random     = new Random(16L)
    val assertions = List(("A", "B", "DE"), ("E", "D", "B"), ("E", "C", "AB"), ("C", "D", "AB"))
    val labelings = letters("ABCE").permutations.toList.map {
      case List(centre, tr, tl, bl) =>
        List((centre, tr), (centre, bl), (tr, tl), (tr, "D"), ("D", bl), (bl, tl)).map { case (x, y) => s"$x->$y" }.mkString(" ")
      case _ => ""
    }.filter(edges => assertions.forall { case (x, y, z) => dsep(dag(edges), x, y, letters(z)) })
    labelings.nonEmpty must beTrue
    labelings.forall { edges =>
      val p = jointOf(dag(edges, random = random))
      assertions.forall { case (x, y, z) => independentGiven(p, v(x), v(y), letters(z).map(v)) }
    } must beTrue
  }

  // 4e/13/DSEP
  "ch4e13_ex17: d-separation, and the search problem that finds an active trail" in {
    val bn = dag("A->B B->C B->D C->E C->F D->F D->G")
    // (a) as in the authors' answer
    letters("ACDFG").filter(y => dsep(bn, "E", y, List("B"))) must_== List("A", "D", "G")
    letters("ACDE").filter(y => dsep(bn, "G", y, List("B", "F"))) must_== List("A")
    // (b) the search problem finds Y exactly when X and Y are not d-separated
    val names = bn.variables.map(_.name)
    (for {
      x <- names
      y <- names
      if x != y
      k <- (0 to 2).toList
      z <- names.filter(w => w != x && w != y).combinations(k).toList
    } yield dsepSearch.search(new DSeparationProblem(bn, x, y, z.toSet), ("", "")).isEmpty == dsep(bn, x, y, z))
      .forall(identity) must beTrue
  }

  // 4e/13/MUMP
  "ch4e13_ex18: the joint of the figure, its queries, and d-separation on the second figure" in {
    // the CPTs of the figure: P(+i) = .8, P(+r) = .4, P(+m | I, R)
    val bn = boolNet(List(("I", Nil, cpt0(0.8)), ("R", Nil, cpt0(0.4)), ("M", List("I", "R"), cpt2(0.0, 0.0, 0.7, 0.2))))
    val p  = jointOf(bn)
    // (a) the rows given in the question, and the completed table sums to 1
    val rows = List((false, true, true) -> 0.056, (false, true, false) -> 0.024, (false, false, true) -> 0.024,
      (false, false, false) -> 0.096)
    rows.forall { case ((i, r, m), q) => close(prob(p, ev("I" -> i, "R" -> r, "M" -> m)), q) } must beTrue
    close(p.table.values.sum, 1.0) must beTrue
    // (b), (c) enumeration agrees with the sums over the table and with elimination
    close(EnumerationAsk(v("M"), ev(), bn)(true), prob(p, ev("M" -> true))) must beTrue
    close(EnumerationAsk(v("R"), ev("M" -> true), bn)(true), prob(p, ev("R" -> true, "M" -> true)) / prob(p, ev("M" -> true))) must beTrue
    close(EnumerationAsk(v("R"), ev("M" -> true), bn)(true), EliminationAsk(v("R"), ev("M" -> true), bn)(true)) must beTrue
    // (d) on the net of the second figure, d-separation agrees with a generic net
    val big = dag("V->I V->R F->R I->M R->M", random = new Random(18L))
    val q   = jointOf(big)
    List(("V", "M", "IR"), ("V", "M", "R"), ("M", "F", "R"), ("V", "F", ""), ("V", "F", "M"), ("V", "F", "I")).forall {
      case (x, y, z) => dsep(big, x, y, letters(z)) == independentGiven(q, v(x), v(y), letters(z).map(v))
    } must beTrue
  }

  // 4e/13/NINE
  "ch4e13_ex19: the variables of the 3 x 3 grid d-separated from X31" in {
    val edges = (for {
      i <- List(1, 2, 3)
      j <- List(1, 2)
    } yield s"X$i$j->X$i${j + 1}") ++ (for {
      i <- List(1, 2)
      j <- List(1, 2, 3)
    } yield s"X$i$j->X${i + 1}$j")
    val bn     = dag(edges.mkString(" "))
    val others = bn.variables.map(_.name).filter(_ != "X31")
    def separated(z: List[String]): List[String] = others.filter(w => !z.contains(w) && dsep(bn, "X31", w, z)).sorted
    // as in the authors' answer (which marks (c) to be checked: it is right)
    separated(Nil) must_== Nil
    separated(List("X11")) must_== List("X12", "X13")
    separated(List("X11", "X33")) must_== Nil
  }

  // 4e/13/EDGD
  "ch4e13_ex20: the orientations of the skeletons that meet the constraints of independence" in {
    val random = new Random(20L)
    val parts = List(
      ("A-B B-C C-D C-E B-F F-G G-H", List(("D", "G", ""), ("D", "E", ""), ("H", "F", "")), List(("D", "A", ""))),
      ("B-C C-D C-E B-F F-G G-C", List(("D", "F", ""), ("D", "E", "")), List(("D", "G", "")))
    )
    parts.forall {
      case (skeleton, holding, failing) =>
        val found = orientations(skeleton).filter(e => satisfies(dag(e), holding, failing))
        found.nonEmpty && found.forall { edges =>
          val p = jointOf(dag(edges, random = random))
          holding.forall { case (x, y, z) => independentGiven(p, v(x), v(y), letters(z).map(v)) } &&
          !failing.exists { case (x, y, z) => independentGiven(p, v(x), v(y), letters(z).map(v)) }
        }
    } must beTrue
  }

  // 4e/13/PABC
  "ch4e13_ex21: the graphs where P(A, B) P(C) = P(A) P(B, C) holds" in {
    val random = new Random(21L)
    val holding = pabc.collect {
      case (g, edges) if {
            val p = jointOf(dag(edges, "A B C", random))
            val numbers = events(letters("ABC").map(v)).forall { e =>
              close(prob(p, restrict(e, List("A", "B"))) * prob(p, restrict(e, List("C"))),
                prob(p, restrict(e, List("A"))) * prob(p, restrict(e, List("B", "C"))))
            }
            // the equation holds exactly when B is independent of A and C
            require(numbers == dag(edges, "A B C").dSeparated(Set(v("B")), Set(v("A"), v("C"))))
            numbers
          } => g
    }
    holding must_== List(1, 3, 4) // as in the authors' answer
  }

  // 4e/13/GTEN
  "ch4e13_ex22: d-separation and fitting each graph to a generic distribution of B agree" in {
    val random = new Random(22L)
    bten.forall { edges =>
      val b = dag(edges, "A B C", random)
      val p = jointOf(b)
      gten.collect { case (g, s) if canRepresent(dag(s, "A B C"), b) => g }.toSet ==
        gten.collect { case (g, s) if fits(dag(s, "A B C"), p) => g }.toSet
    } must beTrue
  }

  // 4e/13/DOOM
  "ch4e13_ex23: the queries on the network of the doom" in {
    val bn = boolNet(List(("E", Nil, cpt0(0.4)), ("M", Nil, cpt0(0.1)), ("S", List("E", "M"), cpt2(1.0, 0.8, 0.3, 0.1)),
      ("B", List("M"), cpt1(1.0, 0.1))))
    val p = jointOf(bn)
    // as in the authors' answer
    round4(prob(p, ev("E" -> false, "S" -> false, "M" -> false, "B" -> false))) must_== 0.4374
    round4(EnumerationAsk(v("B"), ev(), bn)(true)) must_== 0.19
    round4(EnumerationAsk(v("M"), ev("B" -> true), bn)(true)) must_== 0.5263
    round4(EnumerationAsk(v("M"), ev("S" -> true, "B" -> true, "E" -> true), bn)(true)) must_== 0.5814
    round4(EnumerationAsk(v("E"), ev("M" -> true), bn)(true)) must_== 0.4
    close(EliminationAsk(v("M"), ev("S" -> true, "B" -> true, "E" -> true), bn)(true),
      EnumerationAsk(v("M"), ev("S" -> true, "B" -> true, "E" -> true), bn)(true)) must beTrue
  }

  // 4e/13/BGEN
  "ch4e13_ex24: enumeration, elimination and d-separation on the network of G, A, B, S" in {
    val bn = boolNet(List(("G", Nil, cpt0(0.1)), ("A", List("G"), cpt1(1.0, 0.1)), ("B", Nil, cpt0(0.4)),
      ("S", List("A", "B"), cpt2(1.0, 0.9, 0.8, 0.1))))
    val queries = List(("A", ev()), ("A", ev("B" -> true)), ("A", ev("S" -> true, "B" -> true)), ("G", ev("A" -> true)),
      ("G", ev("B" -> true)))
    // enumeration and elimination agree, and (a) is the product of the CPT entries
    queries.forall { case (x, e) => close(EnumerationAsk(v(x), e, bn)(true), EliminationAsk(v(x), e, bn)(true)) } must beTrue
    close(prob(jointOf(bn), ev("G" -> true, "A" -> true, "B" -> true, "S" -> true)), 0.1 * 1.0 * 0.4 * 1.0) must beTrue
    // G and B are d-separated, and the numbers agree
    (dsep(bn, "G", "B") && dsep(bn, "A", "B")) must beTrue
    close(EnumerationAsk(v("G"), ev("B" -> true), bn)(true), EnumerationAsk(v("G"), ev(), bn)(true)) must beTrue
  }

  // 4e/13/BTST
  "ch4e13_ex25: the queries on the network of A, B, T, S, and the independences of two other networks" in {
    val bn = boolNet(List(("A", Nil, cpt0(0.1)), ("B", Nil, cpt0(0.5)), ("T", List("A"), cpt1(1.0, 0.2)),
      ("S", List("A", "B"), cpt2(1.0, 0.8, 1.0, 0.0))))
    // as in the authors' answer
    close(prob(jointOf(bn), ev("A" -> false, "B" -> true, "T" -> false, "S" -> true)), 0.36) must beTrue
    close(EnumerationAsk(v("A"), ev("B" -> true), bn)(true), 0.1) must beTrue
    close(EnumerationAsk(v("A"), ev("T" -> true, "S" -> true, "B" -> true), bn)(true), 5.0 / 14) must beTrue
    close(EnumerationAsk(v("A"), ev("T" -> true, "S" -> true), bn)(true), 0.5) must beTrue
    // (e) a common cause G of A and B removes A independent of B, and B of T
    val aged = dag("G->A G->B A->T A->S B->S")
    (!dsep(aged, "A", "B") && !dsep(aged, "B", "T")) must beTrue
    // (f) on the net of the second figure: only (ii) guaranteed, as in the authors' answer
    val second  = dag("U->V U->W V->X W->X X->Y X->Z W->Z")
    val queries = List(("V", "W", ""), ("V", "W", "U"), ("V", "W", "UY"), ("V", "Z", "UX"), ("X", "Z", "W"))
    queries.map { case (x, y, z) => dsep(second, x, y, letters(z)) } must_== List(false, true, false, false, false)
  }

  // 4e/13/BJNT
  "ch4e13_ex26: the joint of A, B, C and its queries" in {
    val (pa, pb) = (0.25, 0.75)
    val pc       = Map((true, true) -> 1.0, (true, false) -> 0.0, (false, true) -> 0.5, (false, false) -> 0.0)
    val bn = boolNet(List(("A", Nil, cpt0(pa)), ("B", Nil, cpt0(pb)),
      ("C", List("A", "B"), pc.map { case ((a, b), q) => (List(a, b), q) })))
    val p = jointOf(bn)
    // (a) the joint is P(A) P(B) P(C | A, B)
    events(letters("ABC").map(v)).forall { e =>
      val (a, b, c) = (e(v("A")), e(v("B")), e(v("C")))
      close(prob(p, e), (if (a) pa else 1 - pa) * (if (b) pb else 1 - pb) * (if (c) pc((a, b)) else 1 - pc((a, b))))
    } must beTrue
    // (b)-(d) enumeration agrees with the sums over the joint and with elimination
    close(EnumerationAsk(v("C"), ev(), bn)(true), prob(p, ev("C" -> true))) must beTrue
    close(EnumerationAsk(v("A"), ev("B" -> true), bn)(true) * EnumerationAsk(v("B"), ev(), bn)(true),
      prob(p, ev("A" -> true, "B" -> true))) must beTrue
    close(EnumerationAsk(v("A"), ev("B" -> true, "C" -> true), bn)(true) * EliminationAsk(v("B"), ev("C" -> true), bn)(true),
      prob(p, ev("A" -> true, "B" -> true, "C" -> true)) / prob(p, ev("C" -> true))) must beTrue
  }

  // 4e/13/BJTW
  "ch4e13_ex27: the queries on the network of A, B, C, D" in {
    val bn = boolNet(List(("A", Nil, cpt0(0.8)), ("B", List("A"), cpt1(0.8, 0.5)), ("C", List("B"), cpt1(0.8, 0.5)),
      ("D", List("B"), cpt1(0.7, 0.1))))
    // as in the authors' answer
    close(EnumerationAsk(v("A"), ev(), bn)(true), 0.8) must beTrue
    close(prob(jointOf(bn), ev("A" -> true, "B" -> false, "C" -> false, "D" -> true)), 0.008) must beTrue
    round3(EnumerationAsk(v("A"), ev("B" -> false, "C" -> false, "D" -> true), bn)(true)) must_== 0.615
  }

  // 4e/13/PACL
  "ch4e13_ex28: Pacman's networks, their half table and the decision to fight or run" in {
    // (a), (b) P -> W with 5 pellets out of 20
    val small = boolNet(List(("P", Nil, cpt0(5.0 / 20)), ("W", List("P"), cpt1(0.7, 0.2))))
    close(EnumerationAsk(v("W"), ev(), small)(true), EliminationAsk(v("W"), ev(), small)(true)) must beTrue
    close(EnumerationAsk(v("P"), ev("W" -> true), small)(true), EliminationAsk(v("P"), ev("W" -> true), small)(true)) must beTrue
    // (c), (d) the net of the figure
    val bn = boolNet(List(("M", Nil, cpt0(0.5)), ("P", Nil, cpt0(0.25)), ("W", List("M", "P"), cpt2(0.6, 0.1, 0.8, 0.3)),
      ("B", List("P"), cpt1(0.8, 0.4))))
    val p = jointOf(bn)
    close(prob(p, ev("M" -> false, "P" -> true, "W" -> true, "B" -> false)),
      EnumerationAsk(v("M"), ev(), bn)(false) * EnumerationAsk(v("P"), ev("M" -> false), bn)(true) *
        EnumerationAsk(v("W"), ev("M" -> false, "P" -> true), bn)(true) *
        EnumerationAsk(v("B"), ev("M" -> false, "P" -> true, "W" -> true), bn)(false)) must beTrue
    List(("W", "B", ""), ("W", "B", "P"), ("M", "P", ""), ("M", "P", "W"), ("M", "B", ""), ("M", "B", "P"), ("M", "B", "W"))
      .forall { case (x, y, z) => dsep(bn, x, y, letters(z)) == independentGiven(p, v(x), v(y), letters(z).map(v)) } must beTrue
    // (e)-(g) the half table of the question is the joint of the net but for its first entry, .08, where the CPTs of
    // the figure give .5 * .25 * .6 * .8 = .06
    val half = List((true, true, true, true) -> 0.08, (true, true, true, false) -> 0.015, (true, true, false, true) -> 0.04,
      (true, true, false, false) -> 0.01, (true, false, true, true) -> 0.015, (true, false, true, false) -> 0.0225,
      (true, false, false, true) -> 0.135, (true, false, false, false) -> 0.2025)
    half.forall {
      case ((m, pellet, w, b), q) =>
        close(prob(p, ev("M" -> m, "P" -> pellet, "W" -> w, "B" -> b)), q) == ((m, pellet, w, b) != ((true, true, true, true)))
    } must beTrue
    close(prob(p, ev("M" -> true, "P" -> true, "W" -> true, "B" -> true)), 0.06) must beTrue
    // and fighting or running is decided by a decision network on it
    val decision = DecisionNetwork[Boolean, String](bn, List("fight", "run"), List(v("W")),
      (a, s) => if (a == "run") -1.0 else if (s(v("W"))) 10.0 else -5.0)
    val e   = ev("M" -> true, "B" -> true)
    val win = EnumerationAsk(v("W"), e, bn)(true)
    close(decision.expectedUtility("fight", e), 10 * win - 5 * (1 - win)) must beTrue
    decision.bestAction(e) must_== List("fight", "run").maxBy(decision.expectedUtility(_, e))
  }

  // 4e/13/ELIM
  "ch4e13_ex30: the variables that are not ancestors of the query or of the evidence can be dropped" in {
    val bn = dag("A->G B->G G->M C->H M->H M->I I->D I->E M->L L->F L->K M->N N->J N->O J->O M->P M->Q P->R Q->R",
      random = new Random(30L))
    val keep   = ancestors(bn, List("Q", "E"))
    val pruned = BayesNet(bn.nodes.filter(n => keep(n.variable.name)))
    close(EliminationAsk(v("Q"), ev("E" -> true), bn)(true), EnumerationAsk(v("Q"), ev("E" -> true), pruned)(true)) must beTrue
    keep.size must beLessThan(bn.variables.size)
  }

  // 4e/13/ELMU
  "ch4e13_ex31: the factors of variable elimination in the order U, V, W, T, X, and the best order" in {
    val bn = dag("U->W V->W V->X V->T W->Y X->Y T->Z", random = new Random(31L))
    val (posterior, steps) = trace(bn, "Z", ev("Y" -> true), letters("UVWTX"))
    // the factors of the authors' answer, +y left out
    steps.map { case (x, scope) => (x.name, scope.map(_.name).toList.sorted) } must_== List(
      ("U", List("V", "W")), ("V", List("T", "W", "X")), ("W", List("T", "X")), ("T", List("X", "Z")), ("X", List("Z"))
    )
    close(posterior(true), EnumerationAsk(v("Z"), ev("Y" -> true), bn)(true)) must beTrue
    // (d) T, X, W, U, V keeps every factor at 2 variables, the fewest of any order
    largest(trace(bn, "Z", ev("Y" -> true), letters("TXWUV"))._2) must_== 2
    letters("UVWTX").permutations.map(order => largest(trace(bn, "Z", ev("Y" -> true), order)._2)).min must_== 2
  }

  // 4e/13/ELMO
  "ch4e13_ex33: uniform-cost search for the elimination order with the smallest factors" in {
    val bn      = dag("A->B B->C B->D C->E D->E", random = new Random(33L))
    val problem = new EliminationOrder(bn, "D", ev("E" -> true, "C" -> true))
    val order   = orderSearch.search(problem, "").get
    // first A and then B, with cost 4 + 4 = 8, as in the authors' answer
    order must_== List("A", "B")
    order.indices.map(i => problem.stepCost(order.take(i), order(i), order.take(i + 1))).sum must_== 8
    // first B and then A costs 8 + 4 = 12
    problem.stepCost(Nil, "B", List("B")) + problem.stepCost(List("B"), "A", List("B", "A")) must_== 12
  }

  // 4e/13/TANB
  "ch4e13_ex34: the tree-augmented naive Bayes model, by enumeration and by elimination in every order" in {
    val bn       = dag("Y->X1 Y->X2 Y->X3 Y->X4 Y->X5 Y->X6 X1->X2 X2->X3 X2->X4 X4->X5 X4->X6", random = new Random(34L))
    val features = (1 to 6).toList.map(i => v(s"X$i"))
    // (a), (b) the class of largest posterior, with no evidence and with all the features
    close(EnumerationAsk(v("Y"), ev(), bn)(true), EliminationAsk(v("Y"), ev(), bn)(true)) must beTrue
    events(features).forall(e => close(EnumerationAsk(v("Y"), e, bn)(true), EliminationAsk(v("Y"), e, bn)(true))) must beTrue
    // (c), (d) every order gives the same posterior; the best ones keep the factors smallest
    List(("Y", ev("X5" -> true)), ("X3", ev("X5" -> true))).forall {
      case (x, e) =>
        val exact  = EnumerationAsk(v(x), e, bn)(true)
        val hidden = bn.variables.map(_.name).filter(n => n != x && !e.contains(v(n)))
        val runs   = hidden.permutations.toList.map(order => trace(bn, x, e, order))
        val sizes  = runs.map(run => largest(run._2))
        runs.forall(run => close(run._1(true), exact)) && sizes.min < sizes.max
    } must beTrue
  }

  // 4e/13/CHEA
  "ch4e13_ex35: the honest dealer, by enumeration and elimination, and the value of knowing it" in {
    val h  = RandomVariable[String]("H", List("T", "F"))
    val d  = RandomVariable[String]("D", List("5", "10", "11"))
    val cv = RandomVariable[String]("C", List("T", "F"))
    def tf(q: Double): Distribution[String] = Map("T" -> q, "F" -> (1 - q))
    val bn = BayesNet[String](
      List(
        BayesNode[String](h, Nil, Map(List.empty[String] -> tf(4.0 / 5))),
        BayesNode[String](d, List(h), Map(List("T") -> Map("5" -> 1.0 / 3, "10" -> 1.0 / 3, "11" -> 1.0 / 3),
          List("F") -> Map("5" -> 1.0 / 4, "10" -> 1.0 / 2, "11" -> 1.0 / 4))),
        BayesNode[String](cv, List(h), Map(List("T") -> tf(1.0 / 4), List("F") -> tf(4.0 / 5)))
      )
    )
    // (a), (d) enumeration agrees with elimination
    close(EnumerationAsk(h, Map(d -> "11"), bn)("F"), EliminationAsk(h, Map(d -> "11"), bn)("F")) must beTrue
    val e      = Map(d -> "10", cv -> "T")
    val honest = EnumerationAsk(h, e, bn)("T")
    close(honest, EliminationAsk(h, e, bn)("T")) must beTrue
    // (c) the net asserts D independent of C given H, and nothing else
    (for {
      hv <- h.domain
      cvalue <- cv.domain
      dv <- d.domain
    } yield close(EnumerationAsk(d, Map(h -> hv, cv -> cvalue), bn)(dv), EnumerationAsk(d, Map(h -> hv), bn)(dv))).forall(identity) must beTrue
    // (e), (f) the decision network and the value of perfect information on H
    val payoff   = Map(("arrest", "F") -> 4.0, ("arrest", "T") -> -10.0, ("continue", "F") -> -2.0, ("continue", "T") -> 1.0)
    val decision = DecisionNetwork[String, String](bn, List("arrest", "continue"), List(h), (a, s) => payoff((a, s(h))))
    List("arrest", "continue").forall { a =>
      close(decision.expectedUtility(a, e), honest * payoff((a, "T")) + (1 - honest) * payoff((a, "F")))
    } must beTrue
    val withInfo = List(("T", honest), ("F", 1 - honest)).map { case (hv, q) => q * decision.meu(e.updated(h, hv)) }.sum
    (withInfo - decision.meu(e) >= -1e-12) must beTrue
  }

  // 4e/13/VELT
  "ch4e13_ex36: the pointwise product of two factors and the sum over B" in {
    val (a, b, d) = (v("A"), v("B"), v("D"))
    val f1 = Factor[Boolean](List(a, b), Map(List(true, true) -> 0.1, List(true, false) -> 0.5, List(false, true) -> 0.2,
      List(false, false) -> 0.5))
    val f3 = Factor[Boolean](List(b, d), Map(List(true, true) -> 0.2, List(true, false) -> 0.2, List(false, true) -> 0.5,
      List(false, false) -> 0.1))
    val joined = f1.pointwiseProduct(f3)
    val table = events(List(a, b, d)).map(e => ((e(a), e(b), e(d)), round4(joined.value(e)))).toMap
    // as in the authors' answer
    table must_== Map((true, true, true) -> 0.02, (true, true, false) -> 0.02, (true, false, true) -> 0.25,
      (true, false, false) -> 0.05, (false, true, true) -> 0.04, (false, true, false) -> 0.04, (false, false, true) -> 0.25,
      (false, false, false) -> 0.05)
    val f4 = joined.sumOut(b)
    events(List(a, d)).map(e => ((e(a), e(d)), round4(f4.value(e)))).toMap must_==
      Map((true, true) -> 0.27, (true, false) -> 0.07, (false, true) -> 0.29, (false, false) -> 0.09)
  }

  // 4e/13/BPAH
  "ch4e13_ex37: the factors of the elimination in the order B, E, C, F, D" in {
    val bn = dag("A->D B->E C->F D->H E->H F->H", random = new Random(37L))
    val order = letters("BECFD")
    val (posterior, steps) = trace(bn, "A", ev("H" -> true), order)
    steps.map(_._1.name) must_== order
    close(posterior(true), EnumerationAsk(v("A"), ev("H" -> true), bn)(true)) must beTrue
    // each factor is over variables still to be eliminated, or the query
    steps.zipWithIndex.forall {
      case ((_, scope), i) => scope.map(_.name).subsetOf(order.drop(i + 1).toSet + "A")
    } must beTrue
  }

  // 4e/13/LATT
  "ch4e13_ex38: eliminating row by row from the corner of the evidence keeps the factors small" in {
    val (m, n) = (4, 5)
    val edges = (for {
      i <- (1 to m).toList
      j <- (1 until n).toList
    } yield s"V$i$j->V$i${j + 1}") ++ (for {
      i <- (1 until m).toList
      j <- (1 to n).toList
    } yield s"V$i$j->V${i + 1}$j")
    val bn     = dag(edges.mkString(" "), random = new Random(38L))
    val e      = ev(s"V$m$n" -> true)
    val hidden = bn.variables.map(_.name).filter(x => x != "V11" && !e.contains(v(x)))
    // and gives the posterior of the default order of Elimination-Ask
    val order              = hidden.sortBy(x => (-(x.charAt(1) - '0'), -(x.charAt(2) - '0')))
    val (posterior, steps) = trace(bn, "V11", e, order)
    val (default, defaultSteps) = EliminationAsk.trace(v("V11"), e, bn)
    close(posterior(true), default(true)) must beTrue
    largest(steps) must beLessThanOrEqualTo(largest(defaultSteps))
  }

  // 4e/13/CUTS
  "ch4e13_ex39: cutset conditioning on A leaves the factors of the network without A" in {
    val random = new Random(39L)
    val n      = dag("A->B A->C A->D A->E A->G B->E C->F D->G E->H F->H G->H", random = random)
    val n1     = dag("B->E C->F D->G E->H F->H G->H", random = random)
    // (a) alphabetical elimination, as in the authors' answer
    biggest(trace(n, "H", ev("F" -> true), letters("ABCDEG"))._2) must_== letters("BCDEG")
    biggest(trace(n1, "H", ev("F" -> true), letters("BCDEG"))._2) must_== List("G", "H")
    // (b) with A instantiated the factors are those of N'
    List(true, false).forall(a => largest(trace(n, "H", ev("F" -> true, "A" -> a), letters("BCDEG"))._2) == 2) must beTrue
    // (c) the two instantiated results, weighted by P(a | +f), give P(H | +f)
    val combined = List(true, false).map { a =>
      EliminationAsk(v("H"), ev("F" -> true, "A" -> a), n)(true) * EnumerationAsk(v("A"), ev("F" -> true), n)(a)
    }.sum
    close(combined, EnumerationAsk(v("H"), ev("F" -> true), n)(true)) must beTrue
  }

  // 4e/13/WMCX
  "ch4e13_ex40: weighted model counting, and the translation of a network into a sentence whose count is P" in {
    val (a, b, c) = (Atom("A"), Atom("B"), Atom("C"))
    // (a) the value given in the question
    val s = (a | b) & (!b | !c) & (!b | c)
    close(wmc(s, List("A", "B", "C").map(x => (x, Map(true -> 0.7, false -> 0.3))).toMap), 0.21) must beTrue
    // (b) a translation of the chain A -> B -> C: a parameter symbol R for each row of each CPT, true exactly in the
    // worlds that use that row, weighted by its entry
    val bn = dag("A->B B->C", random = new Random(40L))
    def literal(name: String, value: Boolean): Sentence = if (value) Atom(name) else Not(Atom(name))
    def mark(value: Boolean): String = if (value) "T" else "F"
    val parameters = bn.nodes.flatMap { node =>
      Factor.assignments(node.parents).flatMap { row =>
        List(true, false).map { value =>
          val r     = s"R${node.variable.name}${mark(value)}${row.map(mark).mkString}"
          val world = Sentence.conjunction(literal(node.variable.name, value) :: node.parents.zip(row).map { case (x, y) => literal(x.name, y) })
          val q     = node.cpt(row)(true)
          (Atom(r) <=> world, r -> Map(true -> (if (value) q else 1 - q), false -> 1.0))
        }
      }
    }
    val weight = parameters.map(_._2).toMap ++ bn.variables.map(x => (x.name, Map(true -> 1.0, false -> 1.0)))
    val sentence = Sentence.conjunction(parameters.map(_._1))
    List(ev(), ev("C" -> true), ev("A" -> false, "C" -> true)).forall { evidence =>
      val observed = evidence.toList.map { case (x, value) => literal(x.name, value) }
      val pTrue    = wmc(Sentence.conjunction(sentence :: Atom("B") :: observed), weight)
      val pFalse   = wmc(Sentence.conjunction(sentence :: Not(Atom("B")) :: observed), weight)
      close(pTrue / (pTrue + pFalse), EnumerationAsk(v("B"), evidence, bn)(true))
    } must beTrue
  }

  // 4e/13/BLNK
  "ch4e13_ex41: the Markov blankets of the network, and the d-separation they give" in {
    val bn       = dag("A->E A->B B->C B->E B->F B->I C->D C->F C->G D->G D->K E->H E->I F->G F->I F->J G->J G->K")
    val blankets = bn.variables.map(x => (x.name, bn.markovBlanket(x).toList.map(_.name).sorted.mkString)).toMap
    // as in the authors' answer for A, C, G, H, I, J, K; for B, D, E, F the authors' answer leaves out the other
    // parents of a child (B: I, via E -> I and F -> I; D: F, via F -> G; E: F, via F -> I; F: D and E, via D -> G and
    // E -> I)
    blankets must_== Map("A" -> "BE", "B" -> "ACEFI", "C" -> "BDFG", "D" -> "CFGK", "E" -> "ABFHI", "F" -> "BCDEGIJ",
      "G" -> "CDFJK", "H" -> "E", "I" -> "BEF", "J" -> "FG", "K" -> "DG")
    // given its blanket, each variable is d-separated from the rest
    blankets.forall {
      case (x, mb) =>
        val rest = bn.variables.filter(w => w.name != x && !mb.contains(w.name))
        rest.isEmpty || bn.dSeparated(Set(v(x)), rest.toSet, letters(mb).map(v).toSet)
    } must beTrue
  }

  // 4e/13/XYZS
  "ch4e13_ex42: rejection sampling and likelihood weighting converge to P(Y | x, z)" in {
    val bn = boolNet(List(("X", Nil, cpt0(2.0 / 5)), ("Y", List("X"), cpt1(2.0 / 3, 3.0 / 4)), ("Z", List("Y"), cpt1(1.0 / 3, 1.0 / 5))))
    val e     = ev("X" -> true, "Z" -> true)
    val exact = EnumerationAsk(v("Y"), e, bn)(true)
    // rejection keeps exactly the samples consistent with the evidence
    val samples = List(ev("X" -> true, "Y" -> true, "Z" -> true), ev("X" -> false, "Y" -> true, "Z" -> true),
      ev("X" -> false, "Y" -> false, "Z" -> true), ev("X" -> true, "Y" -> false, "Z" -> false),
      ev("X" -> true, "Y" -> false, "Z" -> true))
    samples.forall(s => RejectionSampling.isConsistent(s, e) == (s(v("X")) && s(v("Z")))) must beTrue
    // both samplers converge to the exact posterior
    val random = new Random(42L)
    math.abs(RejectionSampling(v("Y"), e, bn, 20000, random)(true) - exact) must beLessThan(0.03)
    math.abs(LikelihoodWeighting(v("Y"), e, bn, 20000, random)(true) - exact) must beLessThan(0.02)
    close(exact, EliminationAsk(v("Y"), e, bn)(true)) must beTrue
  }

  // 4e/13/HIJK
  "ch4e13_ex43: the Markov blankets of A, F, K and their Gibbs distributions" in {
    val bn = dag("A->E B->E B->F C->F C->G D->G E->H E->I F->I F->J G->J G->K", random = new Random(43L))
    // as in the authors' answer
    bn.markovBlanket(v("A")).map(_.name).toList.sorted must_== List("B", "E")
    bn.markovBlanket(v("F")).map(_.name).toList.sorted must_== List("B", "C", "E", "G", "I", "J")
    bn.markovBlanket(v("K")).map(_.name).toList.sorted must_== List("G")
    // and the Gibbs distribution of each, P(X | all the others), is the product of the answer: P(A | +b, +e) ~ P(A)
    // P(+e | A, +b), P(F | ...) ~ P(F | +b, +c) P(+i | +e, F) P(+j | F, +g), P(K | +g)
    val state = bn.variables.map(x => (x, true)).toMap
    def pr(x: String, value: Boolean, event: Event[Boolean]): Double = bn.node(v(x)).p(value, event.updated(v(x), value))
    def normalized(f: Boolean => Double): Double = f(true) / (f(true) + f(false))
    val expected = List(
      "A" -> normalized(a => pr("A", a, state) * pr("E", true, state.updated(v("A"), a))),
      "F" -> normalized(f => pr("F", f, state) * pr("I", true, state.updated(v("F"), f)) * pr("J", true, state.updated(v("F"), f))),
      "K" -> normalized(k => pr("K", k, state))
    )
    expected.forall { case (x, value) => close(EnumerationAsk(v(x), state - v(x), bn)(true), value) } must beTrue
  }

  // 4e/13/DANC
  "ch4e13_ex44: likelihood weighting and rejection sampling on the dancing network" in {
    val bn = boolNet(List(("S", Nil, cpt0(0.9)), ("C", Nil, cpt0(0.5)), ("M", List("S"), cpt1(0.8, 0.1)),
      ("N", List("S"), cpt1(0.7, 0.9)),
      ("D", List("C", "M", "N"), Map(List(true, true, true) -> 0.9, List(true, true, false) -> 0.8, List(true, false, true) -> 0.8,
        List(true, false, false) -> 0.2, List(false, true, true) -> 0.8, List(false, true, false) -> 0.5,
        List(false, false, true) -> 0.6, List(false, false, false) -> 0.1))))
    // the likelihood weight of a sample is the product of the CPT entries of the evidence
    val e = ev("S" -> false, "D" -> false)
    List(ev("S" -> false, "C" -> true, "M" -> true, "N" -> true, "D" -> false),
      ev("S" -> false, "C" -> true, "M" -> false, "N" -> false, "D" -> false)).forall { sample =>
      val weight = e.map { case (x, value) => bn.node(x).p(value, sample) }.product
      0 < weight && weight < 1
    } must beTrue
    // the samplers converge to the exact posteriors
    val random = new Random(44L)
    math.abs(LikelihoodWeighting(v("M"), e, bn, 20000, random)(true) - EnumerationAsk(v("M"), e, bn)(true)) must beLessThan(0.02)
    val exact = EnumerationAsk(v("M"), ev("D" -> true, "S" -> true), bn)(true)
    math.abs(RejectionSampling(v("M"), ev("D" -> true, "S" -> true), bn, 20000, random)(true) - exact) must beLessThan(0.02)
    close(exact, EliminationAsk(v("M"), ev("D" -> true, "S" -> true), bn)(true)) must beTrue
  }

  // 4e/13/MONY
  "ch4e13_ex45: the chain of uniform choices below the previous one, exactly and by sampling" in {
    val values = (1 to 100).toList
    def uniformBelow(k: Int): Distribution[Int] = values.map(x => (x, if (x <= k) 1.0 / k else 0.0)).toMap
    val a = RandomVariable[Int]("A", values)
    val b = RandomVariable[Int]("B", values)
    val c = RandomVariable[Int]("C", values)
    val d = RandomVariable[Int]("D", values)
    val bn = BayesNet[Int](
      BayesNode[Int](a, Nil, Map(List.empty[Int] -> values.map(x => (x, 1.0 / 100)).toMap)) ::
        List((b, a), (c, b), (d, c)).map { case (x, parent) => BayesNode[Int](x, List(parent), values.map(k => (List(k), uniformBelow(k))).toMap) }
    )
    val pb = EliminationAsk(b, Map.empty[RandomVariable[Int], Int], bn)
    // (b), (c) as in the authors' answer
    List(1, 7, 50, 100).forall(k => close(pb(k), (k to 100).map(x => 1.0 / x).sum / 100)) must beTrue
    val pa = EliminationAsk(a, Map(b -> 30), bn)
    (30 to 100).forall(x => close(pa(x) * x, pa(30) * 30)) must beTrue
    // (d) rejection keeps only the first sample, with A > 50: estimate 1
    def event(s: (Int, Int, Int, Int)): Event[Int] = Map(a -> s._1, b -> s._2, c -> s._3, d -> s._4)
    val rejected = List((52, 21, 10, 5), (34, 21, 6, 3), (96, 48, 12, 2), (13, 12, 10, 1), (54, 12, 11, 6), (91, 32, 31, 29))
    rejected.filter(s => RejectionSampling.isConsistent(event(s), Map(d -> 5))) must_== List(rejected.head)
    // (e) the weights P(D = 5 | c) and the estimate, as in the authors' answer (whose question renames A, B, C, D to
    // S, J, B, X)
    val weighted = List((52, 21, 10, 5), (34, 21, 4, 5), (87, 12, 10, 5), (41, 12, 5, 5), (91, 32, 4, 5))
    val weights  = weighted.map(s => bn.node(d).p(5, event(s)))
    weights.map(round4) must_== List(0.1, 0.0, 0.1, 0.2, 0.0)
    close(weights.zip(weighted).collect { case (w, s) if s._1 > 50 => w }.sum / weights.sum, 0.5) must beTrue
    // and the exact value, for comparison
    val exact = EliminationAsk(a, Map(d -> 5), bn)
    round3((51 to 100).map(exact).sum) must_== 0.511
  }

  // 4e/13/SMPL
  "ch4e13_ex46: the probability of a sample, and the frequency with which prior sampling draws it" in {
    val bn = boolNet(List(("R", Nil, cpt0(0.4)), ("E", List("R"), cpt1(0.3, 0.6)), ("W", List("R"), cpt1(0.9, 0.2)),
      ("M", List("E", "W"), cpt2(0.1, 0.45, 0.35, 0.9)), ("F", List("W"), cpt1(0.15, 0.75))))
    val p = jointOf(bn)
    // the hint of the question, P(f, m) = .181, is not what the CPTs of the figure give
    round4(prob(p, ev("F" -> true, "M" -> true))) must_== 0.2682
    close(prob(p, ev("F" -> true, "M" -> true)), EnumerationAsk(v("M"), ev("F" -> true), bn)(true) * EnumerationAsk(v("F"), ev(), bn)(true)) must beTrue
    // the prior probability of a sample is the product of the CPT entries along it
    List(ev("R" -> true, "E" -> true, "W" -> false, "M" -> true, "F" -> true),
      ev("R" -> true, "E" -> false, "W" -> true, "M" -> false, "F" -> true)).forall { sample =>
      close(prob(p, sample), bn.nodes.map(node => node.p(sample(node.variable), sample)).product)
    } must beTrue
    // and prior sampling draws them with that frequency
    val random = new Random(46L)
    val sample = ev("R" -> true, "E" -> false, "W" -> true, "M" -> false, "F" -> true)
    val hits   = List.fill(20000)(PriorSample(bn, random)).count(_ == sample)
    math.abs(hits / 20000.0 - prob(p, sample)) must beLessThan(0.005)
  }

  // 4e/13/SMP2
  "ch4e13_ex48: rejection, likelihood weighting and Gibbs sampling on the network of A, B, C, D" in {
    val bn = boolNet(List(("A", Nil, cpt0(0.1)), ("B", Nil, cpt0(0.7)), ("C", List("A", "B"), cpt2(0.25, 0.5, 0.6, 0.2)),
      ("D", List("C"), cpt1(0.5, 0.8))))
    // (a) the fraction of rejected samples is 1 - P(+a)
    val random = new Random(48L)
    val kept   = List.fill(20000)(PriorSample(bn, random)).count(_(v("A")))
    math.abs((1 - kept / 20000.0) - (1 - EnumerationAsk(v("A"), ev(), bn)(true))) must beLessThan(0.01)
    // (b), (c) likelihood weighting converges to the exact posterior
    val e = ev("A" -> true, "D" -> true)
    math.abs(LikelihoodWeighting(v("B"), e, bn, 20000, random)(false) - EnumerationAsk(v("B"), e, bn)(false)) must beLessThan(0.02)
    // (d) Gibbs sampling handles the downstream evidence of P(C | +d)
    math.abs(GibbsAsk(v("C"), ev("D" -> true), bn, 5000, random)(true) - EnumerationAsk(v("C"), ev("D" -> true), bn)(true)) must
      beLessThan(0.03)
  }

  // 4e/13/ZGZG
  "ch4e13_ex49: the network of diseases and symptoms, and the independences that the expert claims" in {
    val k     = 3
    val edges = (1 to k).map(i => s"D$i->S$i D$i->S${i + 1}").mkString(" ")
    val bn    = dag(edges, random = new Random(49L))
    val symptoms = (1 to k + 1).map(j => s"S$j").toSet
    // (a) D1 is independent of S4, as in the authors' answer, also in the numbers
    dsep(bn, "D1", "S4") must beTrue
    close(EnumerationAsk(v("D1"), ev("S4" -> true), bn)(true), EnumerationAsk(v("D1"), ev(), bn)(true)) must beTrue
    // (b) P(s1, -s2 | D1) = P(s1 | D1) sum_d2 P(d2) P(-s2 | D1, d2), as in the authors' answer
    val p = jointOf(bn)
    List(true, false).forall { d1 =>
      val lhs = prob(p, ev("S1" -> true, "S2" -> false, "D1" -> d1)) / prob(p, ev("D1" -> d1))
      val s1  = bn.node(v("S1")).p(true, ev("D1" -> d1))
      val rhs = s1 * List(true, false).map(d2 => bn.node(v("D2")).p(d2, ev()) * bn.node(v("S2")).p(false, ev("D1" -> d1, "D2" -> d2))).sum
      close(lhs, rhs)
    } must beTrue
    // (d) with the symptoms observed, the blanket of a disease has at most two diseases
    (1 to k).forall(i => bn.markovBlanket(v(s"D$i")).count(x => !symptoms(x.name)) <= 2) must beTrue
    // (g) D1 is not independent of S3 given S1, S2: the expert is wrong
    dsep(bn, "D1", "S3", List("S1", "S2")) must beFalse
  }

  // 4e/13/DOOR
  "ch4e13_ex52: d-separation in the back-door graphs agrees with the numbers" in {
    val random = new Random(52L)
    door.forall {
      case (_, edges) =>
        // the back-door graph: the arrows out of X removed
        val backDoor = edgeList(edges).filterNot(_.startsWith("X->")).mkString(" ")
        val bn       = dag(backDoor, "X Y Z", random)
        val p        = jointOf(bn)
        // d-separation of X and Y, with and without Z, agrees with the numbers
        List(Nil, List("Z")).forall(z => dsep(bn, "X", "Y", z) == independentGiven(p, v("X"), v("Y"), z.map(v)))
    } must beTrue
  }
}

object Exercises4e13Spec {

  type Statement = (String, String, List[String])

  def close(x: Double, y: Double, tolerance: Double = 1e-9): Boolean =
    math.abs(x - y) <= math.max(tolerance * math.max(math.abs(x), math.abs(y)), tolerance)

  def round3(x: Double): Double = math.round(x * 1e3) / 1e3

  def restrict(e: Event[Boolean], names: List[String]): Event[Boolean] = names.map(n => (v(n), e(v(n)))).toMap

  /** The CPT of a node with two parents, its rows in the order (T, T), (T, F), (F, T), (F, F). */
  def cpt2(tt: Double, tf: Double, ft: Double, ff: Double): Map[List[Boolean], Double] =
    Map(List(true, true) -> tt, List(true, false) -> tf, List(false, true) -> ft, List(false, false) -> ff)

  def edgeList(edges: String): List[String] = edges.split(" ").toList.filter(_.nonEmpty)

  def parseEdges(edges: String): List[(String, String)] =
    edgeList(edges).map { e =>
      val ends = e.split("->")
      (ends(0), ends(1))
    }

  def nodesOf(edges: String): String = parseEdges(edges).flatMap { case (a, b) => List(a, b) }.distinct.mkString(" ")

  def without(edges: String, cut: Set[String]): String = edgeList(edges).filterNot(cut).mkString(" ")

  /** A network with the edges "A->B C->B ..." (and the isolated nodes), its CPTs taken from cpts or else drawn at
    * random; the nodes are added parents first.
    */
  def dag(
      edges: String,
      nodes: String = "",
      random: Random = new Random(0L),
      cpts: Map[String, Map[List[Boolean], Distribution[Boolean]]] = Map.empty
  ): BayesNet[Boolean] = {
    val pairs   = parseEdges(edges)
    val names   = (pairs.flatMap { case (a, b) => List(a, b) } ++ edgeList(nodes)).distinct
    val parents = names.map(n => (n, pairs.collect { case (a, b) if b == n => a })).toMap
    @tailrec def order(done: List[String]): List[String] =
      if (done.size == names.size) done
      else {
        val ready = names.filter(n => !done.contains(n) && parents(n).forall(done.contains))
        require(ready.nonEmpty, s"the edges make a cycle: $edges")
        order(done ++ ready)
      }
    BayesNet(order(Nil).map { n =>
      val cpt = cpts.getOrElse(n, Factor.assignments(parents(n).map(v)).map { row =>
        val q = 0.1 + 0.8 * random.nextDouble()
        (row, Map(true -> q, false -> (1 - q)))
      }.toMap)
      BayesNode(v(n), parents(n).map(v), cpt)
    })
  }

  def edgesOf(bn: BayesNet[Boolean]): Set[(String, String)] =
    bn.nodes.flatMap(n => n.parents.map(p => (p.name, n.variable.name))).toSet

  def dsep(bn: BayesNet[Boolean], x: String, y: String, z: List[String] = Nil): Boolean =
    bn.dSeparated(Set(v(x)), Set(v(y)), z.map(v).toSet)

  /** Every (X, Y, Z) with X before Y in variables and Z a subset of the others, each Z extended with fixed. */
  def statements(variables: List[String], fixed: List[String]): List[Statement] =
    variables.tails.toList.flatMap {
      case x :: later =>
        later.flatMap { y =>
          val rest = variables.filter(w => w != x && w != y)
          (0 to rest.size).toList.flatMap(k => rest.combinations(k).toList.map(z => (x, y, z ++ fixed)))
        }
      case Nil => Nil
    }

  /** The (X, Y, Z) over variables (all of bn's by default) that the structure of bn asserts by d-separation; the
    * variables of fixed are added to every Z.
    */
  def independences(bn: BayesNet[Boolean], variables: List[String] = Nil, fixed: List[String] = Nil): Set[Statement] =
    statements((if (variables.isEmpty) bn.variables.map(_.name) else variables).sorted, fixed).collect {
      case (x, y, z) if dsep(bn, x, y, z) => (x, y, z.dropRight(fixed.size))
    }.toSet

  /** Whether g can represent every distribution of h: g asserts no independence that h does not. */
  def canRepresent(g: BayesNet[Boolean], h: BayesNet[Boolean], variables: List[String] = Nil, fixed: List[String] = Nil)
      : Boolean = independences(g, variables).subsetOf(independences(h, variables, fixed))

  /** Whether p factorizes as the product of its conditionals P(X | parents in g). */
  def fits(g: BayesNet[Boolean], p: JointDistribution[Boolean]): Boolean =
    events(p.variables).forall { e =>
      val q = g.nodes.map { n =>
        prob[Boolean](p, (n.variable :: n.parents).map(x => (x, e(x))).toMap) / prob[Boolean](p, n.parents.map(x => (x, e(x))).toMap)
      }.product
      isClose(prob(p, e), q)
    }

  /** Whether g satisfies ok and loses it when any one of its edges is removed. */
  def minimal(g: BayesNet[Boolean], ok: BayesNet[Boolean] => Boolean): Boolean =
    ok(g) && edgesOf(g).forall { edge =>
      !ok(dag((edgesOf(g) - edge).toList.map { case (a, b) => s"$a->$b" }.mkString(" "), g.variables.map(_.name).mkString(" ")))
    }

  val dags: List[(Int, String)] =
    List(1 -> "", 2 -> "A->C", 3 -> "B->A B->C", 4 -> "A->B A->C B->C", 5 -> "A->B B->C", 6 -> "A->B C->B")

  val rmve: List[(String, List[(String, String, String)])] = List(
    ("A->D B->D B->F C->F D->E E->F", List(("A", "B", "F"), ("A", "F", "D"), ("B", "C", ""))),
    ("A->B A->D B->C B->D B->E C->E C->F D->E E->F", List(("A", "D", "B"), ("A", "F", "C"), ("C", "D", "B")))
  )

  /** The smallest sets of edges whose removal makes every relation (X, Y, Z) hold. */
  def removals(edges: String, relations: List[(String, String, String)]): List[Set[String]] = {
    val all   = edgeList(edges)
    val nodes = nodesOf(edges)
    (0 to all.size).iterator.map { k =>
      all.combinations(k).toList.map(_.toSet).filter { cut =>
        relations.forall { case (x, y, z) => dsep(dag(without(edges, cut), nodes), x, y, letters(z)) }
      }
    }.find(_.nonEmpty).getOrElse(Nil)
  }

  def reverse(edges: String): String = parseEdges(edges).map { case (a, b) => s"$b->$a" }.mkString(" ")

  def acyclic(edges: String): Boolean = {
    val pairs = parseEdges(edges)
    val nodes = pairs.flatMap { case (a, b) => List(a, b) }.toSet
    @tailrec def loop(done: Set[String]): Boolean =
      if (done.size == nodes.size) true
      else {
        val ready = (nodes -- done).filter(n => pairs.forall { case (a, b) => b != n || done(a) })
        if (ready.isEmpty) false else loop(done ++ ready)
      }
    loop(Set.empty)
  }

  /** The fewest arrows to add to the reversed net so that it can represent every distribution of the original one. */
  def fewestArrows(original: String, nodes: String): Int = {
    val target   = independences(dag(original, nodes))
    val reversed = edgeList(reverse(original))
    val names    = edgeList(nodes)
    val candidates = for {
      a <- names
      b <- names
      if a != b && !reversed.contains(s"$a->$b") && !reversed.contains(s"$b->$a")
    } yield s"$a->$b"
    (0 to candidates.size).find { k =>
      candidates.combinations(k).exists { extra =>
        val edges = (reversed ++ extra).mkString(" ")
        acyclic(edges) && independences(dag(edges, nodes)).subsetOf(target)
      }
    }.get
  }

  /** Every DAG over the nodes, as a string of edges, fewest edges first. */
  def allDags(nodes: String): List[String] = {
    val pairs = edgeList(nodes).combinations(2).toList
    val choices = pairs.foldRight(List(List.empty[Option[Boolean]])) { (_, rest) =>
      for {
        c <- List(None, Some(true), Some(false))
        tail <- rest
      } yield c :: tail
    }
    choices
      .map(_.zip(pairs).collect {
        case (Some(forward), List(a, b)) => if (forward) s"$a->$b" else s"$b->$a"
      }.mkString(" "))
      .filter(acyclic)
      .sortBy(e => edgeList(e).size)
  }

  def satisfies(g: BayesNet[Boolean], holding: List[(String, String, String)], failing: List[(String, String, String)])
      : Boolean =
    holding.forall { case (x, y, z) => dsep(g, x, y, letters(z)) } &&
      !failing.exists { case (x, y, z) => dsep(g, x, y, letters(z)) }

  /** P(cls | e) under the naive Bayes model with the class prior and the P(feature | cls) of p, the features in flat
    * given the same conditional for both classes.
    */
  def naiveBayesPosterior(
      p: JointDistribution[Boolean],
      cls: String,
      features: List[String],
      e: Event[Boolean],
      flat: List[String]
  ): Double = {
    val scores = List(true, false).map { c =>
      features.foldLeft(prob(p, ev(cls -> c))) { (score, f) =>
        if (flat.contains(f)) score * 0.5 else score * prob(p, ev(f -> e(v(f)), cls -> c)) / prob(p, ev(cls -> c))
      }
    }
    scores.head / scores.sum
  }

  val cdbv: List[(Int, String)] = List(1 -> "X->Y Y->Z", 2 -> "X->Z W->Y", 3 -> "X->Y W->Y Z->Y", 4 -> "Y->X W->X Z->W",
    5 -> "X->Y Z->W", 6 -> "X->Y W->Z")

  /** The search problem of the authors' answer: a state is a node and the direction, "up" (entered from a child) or
    * "down" (entered from a parent), of an active trail from x; the goal is any state at y.
    */
  final class DSeparationProblem(bn: BayesNet[Boolean], x: String, y: String, z: Set[String])
      extends Problem[(String, String), (String, String)] {
    private val parents  = bn.nodes.map(n => (n.variable.name, n.parents.map(_.name))).toMap
    private val children = parents.keys.map(w => (w, parents.keys.toList.filter(c => parents(c).contains(w)))).toMap
    private val ancestors: Set[String] = {
      @tailrec def loop(frontier: List[String], found: Set[String]): Set[String] = frontier match {
        case Nil                    => found
        case w :: rest if found(w)  => loop(rest, found)
        case w :: rest              => loop(parents(w) ++ rest, found + w)
      }
      loop(z.toList, Set.empty)
    }
    val initialState: (String, String)                = (x, "up")
    def isGoalState(state: (String, String)): Boolean = state._1 == y && !z(state._1)
    def actions(state: (String, String)): List[(String, String)] = {
      val (w, direction) = state
      val up             = parents(w).map(p => (p, "up"))
      val moves =
        if (!z(w)) (if (direction == "up") up else Nil) ++ children(w).map(c => (c, "down"))
        else if (direction == "down") up
        else Nil
      moves ++ (if (direction == "down" && !z(w) && ancestors(w)) up else Nil)
    }
    def result(state: (String, String), action: (String, String)): (String, String) = action
    def stepCost(state: (String, String), action: (String, String), childPrime: (String, String)): Int = 1
  }

  // outside the search objects, so that classTag does not find the implicit tag being defined
  val dsepTag: ClassTag[CostNode[(String, String), (String, String)]] = classTag[CostNode[(String, String), (String, String)]]
  val orderTag: ClassTag[CostNode[List[String], String]]              = classTag[CostNode[List[String], String]]

  object dsepSearch extends UniformCostSearch[(String, String), (String, String)] {
    override implicit val nCT: ClassTag[CostNode[(String, String), (String, String)]] = dsepTag
  }

  /** Every acyclic orientation of the undirected edges "A-B B-C ...". */
  def orientations(skeleton: String): List[String] = {
    val pairs = edgeList(skeleton).map { e =>
      val ends = e.split("-")
      (ends(0), ends(1))
    }
    pairs
      .foldRight(List(List.empty[String])) {
        case ((a, b), rest) =>
          for {
            edge <- List(s"$a->$b", s"$b->$a")
            tail <- rest
          } yield edge :: tail
      }
      .map(_.mkString(" "))
      .filter(acyclic)
  }

  val pabc: List[(Int, String)] = List(1 -> "", 2 -> "A->B", 3 -> "A->C", 4 -> "C->A", 5 -> "A->B A->C C->B",
    6 -> "A->B A->C", 7 -> "A->C C->B", 8 -> "B->C C->A")

  val gten: List[(Int, String)] = List(1 -> "", 2 -> "A->B", 3 -> "B->C", 4 -> "A->C B->C", 5 -> "C->A C->B",
    6 -> "B->A B->C", 7 -> "C->A A->B", 8 -> "C->B B->A", 9 -> "A->B A->C B->C", 10 -> "B->A C->A B->C")

  val bten: List[String] = List("C->A", "A->B B->C", "A->B C->B")

  def ancestors(bn: BayesNet[Boolean], variables: List[String]): Set[String] = {
    @tailrec def loop(frontier: List[RandomVariable[Boolean]], found: Set[String]): Set[String] = frontier match {
      case Nil                          => found
      case x :: rest if found(x.name)   => loop(rest, found)
      case x :: rest                    => loop(bn.node(x).parents ++ rest, found + x.name)
    }
    loop(variables.map(v), Set.empty)
  }

  /** P(x | e) by Elimination-Ask with the hidden variables summed out in the given order, and its steps. */
  def trace(bn: BayesNet[Boolean], x: String, e: Event[Boolean], order: List[String])
      : (Distribution[Boolean], List[EliminationAsk.Step[Boolean]]) =
    EliminationAsk.trace(v(x), e, bn, Some(order.map(v)))

  def largest(steps: List[EliminationAsk.Step[Boolean]]): Int = steps.map(_._2.size).max

  /** The variables of the first largest factor that the steps create. */
  def biggest(steps: List[EliminationAsk.Step[Boolean]]): List[String] =
    steps.map(_._2).reduceLeft((a, b) => if (b.size > a.size) b else a).map(_.name).toList.sorted

  /** The search of the authors' answer: a state is the list of the variables eliminated so far, an action
    * eliminates one more, and its cost is the size of the table that the join step creates, i.e., of the product of
    * the factors that mention the variable, before it is summed out.
    */
  final class EliminationOrder(bn: BayesNet[Boolean], x: String, e: Event[Boolean]) extends Problem[List[String], String] {
    val hidden: List[String]                     = bn.variables.map(_.name).filter(n => n != x && !e.contains(v(n)))
    val initialState: List[String]               = Nil
    def isGoalState(state: List[String]): Boolean = state.size == hidden.size
    def actions(state: List[String]): List[String] = hidden.filterNot(state.contains)
    def result(state: List[String], action: String): List[String] = state :+ action
    def stepCost(state: List[String], action: String, childPrime: List[String]): Int = {
      val steps = trace(bn, x, e, childPrime ++ hidden.filterNot(childPrime.contains))._2
      val (variable, scope) = steps(state.size)
      1 << (scope + variable).size
    }
  }

  object orderSearch extends UniformCostSearch[List[String], String] {
    override implicit val nCT: ClassTag[CostNode[List[String], String]] = orderTag
  }

  /** Weighted model count: the sum over the models of the sentence of the product of the weights of their literals
    * (weight maps each symbol to its weight when true and when false).
    */
  def wmc(sentence: Sentence, weight: Map[String, Map[Boolean, Double]]): Double = {
    val symbols = sentence.symbols.sortBy(_.name)
    val models = symbols.foldLeft(List(Map.empty[Atom, Boolean])) { (partial, s) =>
      for {
        m     <- partial
        value <- List(true, false)
      } yield m.updated(s, value)
    }
    models.filter(m => Sentence.plTrue(sentence, m).contains(true)).map { m =>
      m.map { case (s, value) => weight(s.name)(value) }.product
    }.sum
  }

  val door: List[(Int, String)] = List(1 -> "Z->X Z->Y X->Y", 2 -> "Z->X X->Y U->Z U->Y", 3 -> "Z->Y X->Y U->Z U->X",
    4 -> "Z->X Z->A X->A A->Y", 5 -> "Z->X X->A A->Y U->Z U->A", 6 -> "Z->A X->A A->Y U->Z U->X",
    7 -> "X->Y U->Z V->Z U->X V->Y", 8 -> "Z->Y X->Y", 9 -> "Z->X X->Y", 10 -> "Z->X X->Y U->X U->Y", 11 -> "Z->Y X->Z",
    12 -> "A->Z X->A A->Y", 13 -> "Z->A X->A A->Y", 14 -> "X->Z X->Y", 15 -> "X->Z Z->A X->Y U->A U->Y",
    16 -> "X->Z X->Y U->Z U->Y", 17 -> "X->Z Y->Z X->Y", 18 -> "Y->Z X->Y")
}
