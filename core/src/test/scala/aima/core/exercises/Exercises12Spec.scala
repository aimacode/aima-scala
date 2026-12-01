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
  }

  // 12-Knowledge-Representation/ex_29
  "ch12_ex29: the product description is parsed into its category and constraints, which select the offers" in {
    val (category, modifiers) = parseDescription("computer with CPU > 2.5 GHz and price < $500")
    category must beEqualTo("computer")
    modifiers must beEqualTo(List(("CPU", Some(">"), Some(2.5)), ("price", Some("<"), Some(500.0))))
    val offers = List(Map("CPU" -> 3.0, "price" -> 450.0), Map("CPU" -> 2.0, "price" -> 300.0), Map("CPU" -> 3.2, "price" -> 700.0))
    offers.filter(matches(_, modifiers)) must beEqualTo(List(offers.head))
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
