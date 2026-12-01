package aima.core.learning.knowledge

import aima.core.learning.Restaurant
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class KnowledgeInLearningSpec extends Specification {
  import Hypotheses._

  def goalExample(goal: Boolean, attributes: (String, String)*): GoalExample = GoalExample(attributes.toMap, goal)

  val party: List[GoalExample] = List(
    goalExample(true, "Pizza" -> "Yes", "Soda" -> "No"),
    goalExample(true, "Pizza" -> "Yes", "Soda" -> "Yes"),
    goalExample(false, "Pizza" -> "No", "Soda" -> "No")
  )

  val animalsUmbrellas: List[GoalExample] = List(
    goalExample(true, "Species" -> "Cat", "Rain" -> "Yes", "Coat" -> "No"),
    goalExample(true, "Species" -> "Cat", "Rain" -> "Yes", "Coat" -> "Yes"),
    goalExample(true, "Species" -> "Dog", "Rain" -> "Yes", "Coat" -> "Yes"),
    goalExample(false, "Species" -> "Dog", "Rain" -> "Yes", "Coat" -> "No"),
    goalExample(false, "Species" -> "Dog", "Rain" -> "No", "Coat" -> "No"),
    goalExample(false, "Species" -> "Cat", "Rain" -> "No", "Coat" -> "No"),
    goalExample(true, "Species" -> "Cat", "Rain" -> "No", "Coat" -> "Yes")
  )

  val restaurant: List[GoalExample] = GoalExample.fromDataSet(Restaurant.dataSet, "Yes")

  def guesses(examples: List[GoalExample], h: Option[Hypothesis]): Option[List[Boolean]] =
    h.map(hypothesis => examples.map(guessValue(_, hypothesis)))

  "Current-Best-Learning" should {
    "learn a hypothesis consistent with the 12 restaurant examples, from Alternate = Yes" in {
      val h = CurrentBestLearning(restaurant, List(Map("Alternate" -> (Is("Yes"): ValueTest))), new Random(1L))
      guesses(restaurant, h) must_== Some(
        List(true, false, true, true, false, true, false, true, false, false, false, true)
      )
    }
    "learn a hypothesis consistent with the animals and umbrellas, from Species = Cat" in {
      val h = CurrentBestLearning(animalsUmbrellas, List(Map("Species" -> (Is("Cat"): ValueTest))), new Random(2L))
      guesses(animalsUmbrellas, h) must_== Some(List(true, true, true, false, false, false, true))
    }
    "learn a hypothesis consistent with the party, from Pizza = Yes" in {
      val h = CurrentBestLearning(party, List(Map("Pizza" -> (Is("Yes"): ValueTest))), new Random(3L))
      guesses(party, h) must_== Some(List(true, true, false))
    }
    "specialize a false positive and generalize a false negative" in {
      val h: Hypothesis = List(Map("Pizza" -> (Is("Yes"): ValueTest)))
      val wrong         = goalExample(false, "Pizza" -> "Yes", "Soda" -> "Yes")
      val missed        = goalExample(true, "Pizza" -> "No", "Soda" -> "Yes")
      (falsePositive(wrong, h) must beTrue) and
        (CurrentBestLearning.specializations(List(wrong), h, new Random(4L)).forall(isConsistent(wrong, _)) must beTrue) and
        (falseNegative(missed, h) must beTrue) and
        (CurrentBestLearning.generalizations(List(missed), h, new Random(5L)).forall(isConsistent(missed, _)) must beTrue)
    }
  }

  "Version-Space-Learning" should {
    val v = VersionSpaceLearning(party)

    "keep only hypotheses consistent with the party examples, Pizza = Yes among them" in {
      (v.contains(List(Map("Pizza" -> (Is("Yes"): ValueTest)))) must beTrue) and
        (v.forall(consistentWithAll(party, _)) must beTrue)
    }
    "classify the party examples as their goal" in {
      party.map(e => v.exists(guessValue(e, _))) must beEqualTo(List(true, true, false))
    }
  }

  "Minimal-Consistent-Det" should {
    def goal(e: GoalExample): Map[String, String] = e.attributes.updated("GOAL", e.goal.toString)

    val conductance: List[Map[String, String]] = List(
      List("S1", "12", "26", "Cu", "3", "0.59"),
      List("S1", "12", "100", "Cu", "3", "0.57"),
      List("S2", "24", "26", "Cu", "6", "0.59"),
      List("S3", "12", "26", "Pb", "2", "0.05"),
      List("S3", "12", "100", "Pb", "2", "0.04"),
      List("S4", "18", "100", "Pb", "3", "0.04"),
      List("S4", "18", "100", "Pb", "3", "0.04"),
      List("S5", "24", "100", "Pb", "4", "0.04"),
      List("S6", "36", "26", "Pb", "6", "0.05")
    ).map(row => List("Sample", "Mass", "Temp", "Material", "Size", "GOAL").zip(row).toMap)

    "find Pizza for the party, and no attribute for its two positive examples" in {
      (MinimalConsistentDet(party.map(goal), List("Pizza", "Soda"), "GOAL") must_== Some(Set("Pizza"))) and
        (MinimalConsistentDet(party.take(2).map(goal), List("Pizza", "Soda"), "GOAL") must_== Some(Set.empty[String]))
    }
    "need all the attributes of the animals and umbrellas" in {
      MinimalConsistentDet(animalsUmbrellas.map(goal), List("Species", "Rain", "Coat"), "GOAL") must_== Some(Set("Species", "Rain", "Coat"))
    }
    "find that Material and Temperature determine the conductance, as in section 19.4" in {
      (MinimalConsistentDet(conductance, List("Mass", "Temp", "Material", "Size"), "GOAL") must_== Some(Set("Temp", "Material"))) and
        (MinimalConsistentDet(conductance, List("Mass", "Temp", "Size"), "GOAL") must_== Some(Set("Mass", "Temp", "Size")))
    }
  }

  val x: Variable = Variable("x")
  val y: Variable = Variable("y")

  def fact(predicate: String, constants: String*): Literal = Literal(predicate, constants.toList.map(Constant(_)))

  def literal(predicate: String, variables: Variable*): Literal = Literal(predicate, variables.toList)

  def pairs(names: (String, String)*): List[Substitution] =
    names.toList.map { case (a, b) => Map(x -> Constant(a), y -> Constant(b)) }

  val smallFamily: FOILKnowledgeBase = FOILKnowledgeBase(
    List(
      fact("Mother", "Anne", "Peter"),
      fact("Mother", "Anne", "Zara"),
      fact("Mother", "Sarah", "Beatrice"),
      fact("Mother", "Sarah", "Eugenie"),
      fact("Father", "Mark", "Peter"),
      fact("Father", "Mark", "Zara"),
      fact("Father", "Andrew", "Beatrice"),
      fact("Father", "Andrew", "Eugenie"),
      fact("Father", "Philip", "Anne"),
      fact("Father", "Philip", "Andrew"),
      fact("Mother", "Elizabeth", "Anne"),
      fact("Mother", "Elizabeth", "Andrew"),
      fact("Male", "Philip"),
      fact("Male", "Mark"),
      fact("Male", "Andrew"),
      fact("Male", "Peter"),
      fact("Female", "Elizabeth"),
      fact("Female", "Anne"),
      fact("Female", "Sarah"),
      fact("Female", "Zara"),
      fact("Female", "Beatrice"),
      fact("Female", "Eugenie")
    )
  )

  val parent: Literal = literal("Parent", x, y)

  val parentPositive: List[Substitution] = pairs(
    "Elizabeth" -> "Anne",
    "Elizabeth" -> "Andrew",
    "Philip"    -> "Anne",
    "Philip"    -> "Andrew",
    "Anne"      -> "Peter",
    "Anne"      -> "Zara",
    "Mark"      -> "Peter",
    "Mark"      -> "Zara",
    "Andrew"    -> "Beatrice",
    "Andrew"    -> "Eugenie",
    "Sarah"     -> "Beatrice",
    "Sarah"     -> "Eugenie"
  )

  val parentNegative: List[Substitution] =
    pairs("Anne" -> "Eugenie", "Beatrice" -> "Eugenie", "Mark" -> "Elizabeth", "Beatrice" -> "Philip")

  def binding(name: String): Substitution = Map(x -> Constant(name))

  "The knowledge base of FOIL" should {
    "answer the facts told to it" in {
      val kb = smallFamily.tell(fact("Male", "George")).tell(fact("Female", "Mum"))
      (kb.ask(fact("Male", "George")) must beEqualTo(List(Map.empty[Variable, Constant]))) and
        (kb.ask(fact("Female", "George")) must beEmpty) and
        (kb.ask(fact("Male", "Mum")) must beEmpty)
    }
    "extend an example with the constants that satisfy a literal" in {
      (smallFamily.extendExample(binding("Andrew"), literal("Father", x, y)) must haveSize(2)) and
        (smallFamily.extendExample(binding("Andrew"), literal("Mother", x, y)) must beEmpty) and
        (smallFamily.extendExample(binding("Andrew"), literal("Female", y)) must haveSize(6))
    }
    "generate the new literals sharing a variable with the clause" in {
      val p = Variable("p")
      val q = Variable("q")
      (smallFamily.newLiterals(HornClause(literal("P", p), Nil)) must haveSize(8)) and
        (smallFamily.newLiterals(HornClause(literal("P", p, q), Nil)) must haveSize(20))
    }
    "compute the FOIL-gain of Father(x, y) and Male(x) for Parent(x, y)" in {
      (smallFamily.gain(literal("Father", x, y), parentPositive, parentNegative) must beCloseTo(2.49, 0.005)) and
        (smallFamily.gain(literal("Male", x), parentPositive, parentNegative) must beCloseTo(1.16, 0.005))
    }
    "choose the literal of highest gain, the first one on ties" in {
      val negative = List(binding("Elizabeth"), binding("Sarah"))
      val first = smallFamily.chooseLiteral(
        List(literal("Father", x, y), literal("Father", x, y), literal("Mother", x, y), literal("Mother", x, y)),
        List(binding("Philip"), binding("Mark"), binding("Peter")),
        negative
      )
      val second = smallFamily.chooseLiteral(
        List(literal("Father", x, y), literal("Father", y, x), literal("Male", x)),
        List(binding("Philip"), binding("Mark"), binding("Andrew")),
        negative
      )
      (first must beEqualTo(literal("Father", x, y))) and (second must beEqualTo(literal("Father", x, y)))
    }
    "tell the covered examples and return the uncovered ones" in {
      val (kb, uncovered) = smallFamily.updateExamples(parent, parentPositive, pairs("Mark" -> "Peter", "Philip" -> "Anne"))
      (uncovered must haveSize(10)) and
        (uncovered.contains(pairs("Elizabeth" -> "Anne").head) must beTrue) and
        (uncovered.contains(pairs("Philip" -> "Anne").head) must beFalse) and
        (kb.ask(fact("Parent", "Mark", "Peter")) must haveSize(1))
    }
  }

  "FOIL" should {
    "learn a clause of one literal for Parent(x, y)" in {
      smallFamily.newClause(parentPositive, parentNegative, parent).map(_._1.body) must
        beSome(List(literal("Mother", x, y)))
    }

    val (parentClauses, withParent) = smallFamily.foil(parentPositive, parentNegative, parent)

    "learn Parent(x, y) as Mother(x, y) or Father(x, y)" in {
      parentClauses.map(_.body) must beEqualTo(List(List(literal("Mother", x, y)), List(literal("Father", x, y))))
    }
    "learn Grandparent(x, y) as Parent(x, v1) and Parent(v1, y), once Parent is known" in {
      val v1 = Variable("v1")
      val positive = pairs(
        "Elizabeth" -> "Peter",
        "Elizabeth" -> "Zara",
        "Elizabeth" -> "Beatrice",
        "Elizabeth" -> "Eugenie",
        "Philip"    -> "Peter",
        "Philip"    -> "Zara",
        "Philip"    -> "Beatrice",
        "Philip"    -> "Eugenie"
      )
      val negative = pairs(
        "Anne"      -> "Eugenie",
        "Beatrice"  -> "Eugenie",
        "Elizabeth" -> "Andrew",
        "Elizabeth" -> "Anne",
        "Elizabeth" -> "Mark",
        "Elizabeth" -> "Sarah",
        "Philip"    -> "Anne",
        "Philip"    -> "Andrew",
        "Anne"      -> "Peter",
        "Anne"      -> "Zara",
        "Mark"      -> "Peter",
        "Mark"      -> "Zara",
        "Andrew"    -> "Beatrice",
        "Andrew"    -> "Eugenie",
        "Sarah"     -> "Beatrice",
        "Mark"      -> "Elizabeth",
        "Beatrice"  -> "Philip",
        "Peter"     -> "Andrew",
        "Zara"      -> "Mark",
        "Peter"     -> "Anne",
        "Zara"      -> "Eugenie"
      )
      val (clauses, _) = withParent.foil(positive, negative, literal("Grandparent", x, y))
      clauses.map(_.body) must beEqualTo(List(List(literal("Parent", x, v1), literal("Parent", v1, y))))
    }
    "learn the recursive Reach(x, y) of a graph" in {
      val v1    = Variable("v1")
      val links = List("A" -> "B", "B" -> "C", "C" -> "D", "A" -> "E")
      val graph = FOILKnowledgeBase(links.map { case (a, b) => fact("Link", a, b) })
      val reach = List("A" -> "B", "A" -> "C", "A" -> "D", "A" -> "E", "B" -> "C", "B" -> "D", "C" -> "D")
      val nodes = List("A", "B", "C", "D", "E")
      val unreachable = for {
        a <- nodes
        b <- nodes
        if !reach.contains((a, b))
      } yield (a, b)
      val (clauses, _) = graph.foil(pairs(reach: _*), pairs(unreachable: _*), literal("Reach", x, y))
      clauses.map(_.body) must beEqualTo(
        List(
          List(literal("Link", x, y)),
          List(literal("Link", x, v1), literal("Link", v1, y)),
          List(literal("Reach", x, v1), literal("Reach", v1, y))
        )
      )
    }
  }
}
