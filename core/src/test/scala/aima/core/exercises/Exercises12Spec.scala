package aima.core.exercises

import aima.core.logic.fol.{Constant, DefiniteClause, FOLBCAsk, Function, Predicate, Subst, Term, Variable}
import aima.core.search.problems.Romania
import org.specs2.mutable.Specification

/**
 * Tests of the exercises of chapter 12 (Knowledge Representation) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises12Spec extends Specification {
  import Exercises12Spec._

  // 12-Knowledge-Representation/ex_16
  "ch12_ex16: a definite-clause route KB finds a path of roads from Arad to Bucharest within the fuel of the tank" in {
    val (x, y, z, p, n) = (Variable("x"), Variable("y"), Variable("z"), Variable("p"), Variable("n"))
    def atom(name: String, args: Term*): Predicate = Predicate(name, args.toList)
    def cons(h: Term, t: Term): Term                = Function("Cons", List(h, t))
    def succ(t: Term): Term                         = Function("S", List(t))
    val roads = Romania.roadsFromCity.values.flatten.toList
    // Path(x, y, p, n): p is a path of at most n roads from x to y, with n in successor notation
    val kb = roads.map(r => DefiniteClause.fact(atom("Road", Constant(r.from.name), Constant(r.to.name)))) ++ List(
      DefiniteClause.fact(atom("Path", x, x, cons(x, Constant("Nil")), n)),
      DefiniteClause(List(atom("Road", x, y), atom("Path", y, z, p, n)), atom("Path", x, z, cons(x, p), succ(n)))
    )
    val bound  = succ(succ(succ(Constant("Zero"))))
    val answer = FOLBCAsk(kb, atom("Path", Constant("Arad"), Constant("Bucharest"), p, bound)).headOption
    val cities = answer.toList.flatMap(t => names(Subst.term(t, p)))
    cities.headOption must beSome("Arad")
    cities.lastOption must beSome("Bucharest")
    val legs = cities.zip(cities.drop(1)).map {
      case (a, b) => roads.find(r => r.from.name == a && r.to.name == b).map(_.cost)
    }
    legs.forall(_.isDefined) must beTrue
    // 0.02 gallons per mile from a tank of 20 gallons
    0.02 * legs.flatten.sum must beLessThanOrEqualTo(20.0)
    // as in the community answer: the roads out of Arad, a path the query returns, and a 1000-mile range
    roads.filter(_.from.name == "Arad").map(r => r.to.name -> r.cost).toMap must
      beEqualTo(Map("Zerind" -> 75, "Sibiu" -> 140, "Timisoara" -> 118))
    val route = List("Arad", "Sibiu", "Fagaras", "Bucharest").foldRight[Term](Constant("Nil"))((c, t) => cons(Constant(c), t))
    FOLBCAsk(kb, atom("Path", Constant("Arad"), Constant("Bucharest"), route, bound)).headOption must beSome
    (20 / 0.02).round must beEqualTo(1000L)
    1000 must beGreaterThanOrEqualTo(140 + 80 + 97 + 101)
  }

  // 12-Knowledge-Representation/ex_22
  "ch12_ex22: possible worlds tell which announcements of the card game are truthful and what Carlos knows" in {
    val (alice, bob, carlos) = (0, 1, 2)
    // game 1: Alice and Bob do not know; Carlos sees A-A and K-K
    val (known, hands) = carlosAfter(List(alice, bob), Vector("AA", "KK", "AK"))
    known must beTrue
    hands must beEqualTo(Set("AK"))
    List("AA", "KK").forall { wrong =>
      val deal = Vector("AA", "KK", wrong)
      knows(alice, deal, deals) || knows(bob, deal, announceDontKnow(alice, deals))
    } must beTrue
    // games 2 and 3: only A-K for Carlos is consistent with the announcements, and then Carlos knows it
    def game(first: Vector[String], speakers: List[Int]): Boolean =
      deals.filter(_.take(2) == first).forall { deal =>
        val (worlds, truthful) = speakers.foldLeft((deals, true)) {
          case ((w, t), player) => (announceDontKnow(player, w), t && !knows(player, deal, w))
        }
        truthful == (deal(2) == "AK") && (!truthful || knows(carlos, deal, worlds))
      }
    game(Vector("KK", "AK"), List(carlos, alice, bob)) must beTrue
    game(Vector("AK", "AK"), List(alice, carlos, bob, alice)) must beTrue
    // as in the community answer: 19 deals, and in every order of play someone knows his hand at the latest on the
    // 5th turn
    deals.size must beEqualTo(19)
    List(0, 1, 2).permutations.flatMap { order =>
      deals.map { deal =>
        @scala.annotation.tailrec
        def play(worlds: List[Vector[String]], turn: Int): Int =
          if (knows(order(turn % 3), deal, worlds)) turn + 1 else play(announceDontKnow(order(turn % 3), worlds), turn + 1)
        play(deals, 0)
      }
    }.max must beEqualTo(5)
  }

  // 12-Knowledge-Representation/ex_29
  "ch12_ex29: the product description is parsed into its category and constraints, which select the offers" in {
    val (category, modifiers) = parseDescription("computer with CPU > 2.5 GHz and price < $500")
    category must beEqualTo("computer")
    modifiers must beEqualTo(List(("CPU", Some(">"), Some(2.5)), ("price", Some("<"), Some(500.0))))
    val offers = List(Map("CPU" -> 3.0, "price" -> 450.0), Map("CPU" -> 2.0, "price" -> 300.0), Map("CPU" -> 3.2, "price" -> 700.0))
    offers.filter(matches(_, modifiers)) must beEqualTo(List(offers.head))
    // as in the community answer: only the first computer, and a modifier may be a bare attribute
    parseDescription("computer with CPU") must beEqualTo(("computer", List(("CPU", None, None))))
  }

  // 12-Knowledge-Representation/ex_15
  "ch12_ex15: Allen's relations between the six intervals follow from their dates" in {
    // as in the community answer: Allen's relations between the six intervals, from their dates
    val intervals = Map(
      "LK" -> (((1917, 5, 29), (1963, 11, 22))),
      "IK" -> (((1917, 5, 29), (1919, 5, 29))),
      "PK" -> (((1961, 1, 20), (1963, 11, 22))),
      "LJ" -> (((1908, 8, 27), (1973, 1, 22))),
      "PJ" -> (((1963, 11, 22), (1969, 1, 20))),
      "LO" -> (((1961, 8, 4), (2026, 12, 1)))
    )
    val order = Ordering[(Int, Int, Int)]
    import order.mkOrderingOps
    def relation(i: String, j: String): Option[String] = {
      val ((bi, ei), (bj, ej)) = (intervals(i), intervals(j))
      if (ei < bj) Some("Before")
      else if (ei == bj) Some("Meet")
      else if (bi == bj && ei == ej) Some("Equals")
      else if (bi == bj && ei < ej) Some("Starts")
      else if (ei == ej && bi > bj) Some("Finishes")
      else if (bj < bi && ei < ej) Some("During")
      else if (bi < bj && bj < ei && ei < ej) Some("Overlap")
      else None
    }
    val expected = List(
      ("Starts", "IK", "LK"), ("Finishes", "PK", "LK"), ("During", "LK", "LJ"), ("Meet", "LK", "PJ"),
      ("Overlap", "LK", "LO"), ("Before", "IK", "PK"), ("During", "IK", "LJ"), ("Before", "IK", "PJ"),
      ("Before", "IK", "LO"), ("During", "PK", "LJ"), ("Meet", "PK", "PJ"), ("Overlap", "PK", "LO"),
      ("During", "PJ", "LJ"), ("Overlap", "LJ", "LO"), ("During", "PJ", "LO")
    )
    expected.map { case (_, i, j) => Set(i, j) }.toSet.size must beEqualTo(15)
    expected.forall { case (rel, i, j) => relation(i, j).contains(rel) } must beTrue
  }

  // 12-Knowledge-Representation/ex_28
  "ch12_ex28: compatibility, conflicts and replacements of the parts of an order follow from their interfaces" in {
    // as in the community answer: compatibility through interfaces, conflicts and replacements
    val List(x, y, z, k, i, j, o) = List("x", "y", "z", "k", "i", "j", "o").map(Variable(_))
    def atom(name: String, args: Term*): Predicate = Predicate(name, args.toList)
    def fact(name: String, args: String*): DefiniteClause = DefiniteClause.fact(atom(name, args.map(Constant(_)): _*))
    val kb = List(
      DefiniteClause(List(atom("Accepts", x, k, i), atom("Provides", y, k, i)), atom("Compatible", y, x)),
      DefiniteClause(
        List(atom("InOrder", o, x), atom("InOrder", o, y), atom("Accepts", x, k, j), atom("Provides", y, k, i),
          atom("Different", i, j)),
        atom("Conflict", o, y, x)
      ),
      DefiniteClause(
        List(atom("Conflict", o, y, x), atom("Provides", y, k, i), atom("Accepts", x, k, j), atom("Provides", z, k, j)),
        atom("Replacement", o, y, z)
      ),
      fact("Accepts", "CamA", "Battery", "BT40"), fact("Accepts", "CamA", "Card", "SD"),
      fact("Accepts", "CamB", "Battery", "BT60"), fact("Accepts", "CamB", "Card", "CFexpress"),
      fact("Provides", "Bat1", "Battery", "BT40"), fact("Provides", "Bat2", "Battery", "BT60"),
      fact("Provides", "Card1", "Card", "SD"), fact("Provides", "Card2", "Card", "CFexpress"),
      fact("Different", "BT40", "BT60"), fact("Different", "BT60", "BT40"), fact("Different", "SD", "CFexpress"),
      fact("Different", "CFexpress", "SD"), fact("InOrder", "O1", "CamA"), fact("InOrder", "O1", "Bat2")
    )
    def answers(query: Predicate, v: Variable): Set[String] = FOLBCAsk(kb, query).map(Subst.term(_, v).toString).toSet
    answers(atom("Compatible", y, Constant("CamA")), y) must beEqualTo(Set("Bat1", "Card1"))
    answers(atom("Conflict", Constant("O1"), y, x), y) must beEqualTo(Set("Bat2"))
    answers(atom("Replacement", Constant("O1"), Constant("Bat2"), z), z) must beEqualTo(Set("Bat1"))
  }
}

object Exercises12Spec {

  def names(t: Term): List[String] = t match {
    case Function("Cons", List(h, rest)) => h.toString :: names(rest)
    case _                               => Nil
  }

  val hands: List[String] = List("AA", "AK", "KK")

  /** The deals of two cards to Alice, Bob and Carlos from four aces and four kings. */
  val deals: List[Vector[String]] =
    (for { a <- hands; b <- hands; c <- hands } yield Vector(a, b, c))
      .filter(d => d.map(_.count(_ == 'A')).sum <= 4 && d.map(_.count(_ == 'K')).sum <= 4)

  /** A player knows the own hand if every world that looks the same to the player agrees on it. */
  def knows(player: Int, deal: Vector[String], worlds: List[Vector[String]]): Boolean =
    worlds.filter(w => (0 until 3).forall(i => i == player || w(i) == deal(i))).map(_(player)).distinct.size == 1

  def announceDontKnow(player: Int, worlds: List[Vector[String]]): List[Vector[String]] =
    worlds.filterNot(w => knows(player, w, worlds))

  /** The "I don't know" announcements, then whether Carlos knows and the hands he may hold. */
  def carlosAfter(turns: List[Int], deal: Vector[String]): (Boolean, Set[String]) = {
    val worlds = turns.foldLeft(deals)((w, player) => announceDontKnow(player, w))
    (knows(2, deal, worlds), worlds.filter(_.take(2) == deal.take(2)).map(_(2)).toSet)
  }

  private val token = """\s*(with|and|,|=|>|<|\$?[\d.]+\s*(?:GHz|GB)?|[A-Za-z]+)""".r

  /** Description -> Category [Connector Modifier]*, Modifier -> Attribute [Op Value]. */
  def parseDescription(text: String): (String, List[(String, Option[String], Option[Double])]) = {
    val tokens = token.findAllMatchIn(text).map(_.group(1).trim).filter(_.nonEmpty).toList
    @scala.annotation.tailrec
    def modifiers(rest: List[String], acc: List[(String, Option[String], Option[Double])])
        : List[(String, Option[String], Option[Double])] = rest match {
      case _ :: attribute :: op :: value :: tail if Set("=", ">", "<").contains(op) =>
        modifiers(tail, acc :+ ((attribute, Some(op), Some(value.replaceAll("[^\\d.]", "").toDouble))))
      case _ :: attribute :: tail => modifiers(tail, acc :+ ((attribute, None, None)))
      case _                      => acc
    }
    (tokens.head, modifiers(tokens.tail, Nil))
  }

  def matches(product: Map[String, Double], modifiers: List[(String, Option[String], Option[Double])]): Boolean =
    modifiers.forall {
      case (attribute, op, value) =>
        product.get(attribute).exists { v =>
          (op, value) match {
            case (Some("="), Some(x)) => v == x
            case (Some(">"), Some(x)) => v > x
            case (Some("<"), Some(x)) => v < x
            case _                    => true
          }
        }
    }
}
