package aima.core.search.problems

import aima.core.search.csp.CSP

/** The Zebra puzzle (an exercise of chapter 6, 3rd and 4th edition) as a binary CSP: each variable is a color,
  * pet, drink, nationality or brand of cigarettes, and its value the house (1 to 5) it belongs to.
  *
  * From aima-python's csp.py (Zebra).
  *
  * @author Donato Meoli
  */
object Zebra {

  val colors: List[String]    = List("Red", "Yellow", "Blue", "Green", "Ivory")
  val pets: List[String]      = List("Dog", "Fox", "Snails", "Horse", "Zebra")
  val drinks: List[String]    = List("OJ", "Tea", "Coffee", "Milk", "Water")
  val countries: List[String] = List("Englishman", "Spaniard", "Norwegian", "Ukrainian", "Japanese")
  val smokes: List[String]    = List("Kools", "Chesterfields", "Winston", "LuckyStrike", "Parliaments")

  private val categories: List[List[String]] = List(colors, pets, drinks, countries, smokes)

  private sealed trait Relation
  private case object Same    extends Relation
  private case object NextTo  extends Relation
  private case object RightOf extends Relation // the first is in the house just to the right of the second

  private val relations: Map[(String, String), Relation] = Map(
    ("Englishman", "Red")       -> Same,
    ("Spaniard", "Dog")         -> Same,
    ("Chesterfields", "Fox")    -> NextTo,
    ("Norwegian", "Blue")       -> NextTo,
    ("Kools", "Yellow")         -> Same,
    ("Winston", "Snails")       -> Same,
    ("LuckyStrike", "OJ")       -> Same,
    ("Ukrainian", "Tea")        -> Same,
    ("Japanese", "Parliaments") -> Same,
    ("Kools", "Horse")          -> NextTo,
    ("Coffee", "Green")         -> Same,
    ("Green", "Ivory")          -> RightOf
  )

  private def holds(relation: Relation, a: Int, b: Int): Boolean = relation match {
    case Same    => a == b
    case NextTo  => math.abs(a - b) == 1
    case RightOf => a - 1 == b
  }

  def constraint(x: String, a: Int, y: String, b: Int): Boolean =
    relations.get((x, y)) match {
      case Some(relation) => holds(relation, a, b)
      case None =>
        relations.get((y, x)) match {
          case Some(relation) => holds(relation, b, a)
          case None           => !categories.exists(c => c.contains(x) && c.contains(y)) || a != b
        }
    }

  val variables: List[String] = categories.flatten

  /** The puzzle, where the Norwegian lives in the first house and milk is drunk in the middle one. */
  def apply(): CSP[String, Int] = {
    val pairs = relations.keys.toList ++ (for {
      category <- categories
      x        <- category
      y        <- category
      if x != y
    } yield (x, y))
    val neighbors = variables.map { v =>
      v -> variables.filter(w => pairs.contains((v, w)) || pairs.contains((w, v)))
    }.toMap
    val domains = variables.map(v => v -> (1 to 5).toList).toMap ++ Map("Norwegian" -> List(1), "Milk" -> List(3))
    CSP[String, Int](variables, domains, neighbors, constraint)
  }
}
