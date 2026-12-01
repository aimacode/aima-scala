package aima.core.learning.knowledge

import aima.core.learning.DataSet

/**
 * A test on the value of an attribute: equal to a value, or different from it.
 *
 * @author Donato Meoli
 */
sealed trait ValueTest extends Product with Serializable {

  /** Whether the value of the attribute (None if the example lacks it) passes the test. */
  def holds(value: Option[String]): Boolean
}

final case class Is(value: String) extends ValueTest {
  def holds(v: Option[String]): Boolean = v.contains(value)
}

final case class IsNot(value: String) extends ValueTest {
  def holds(v: Option[String]): Boolean = !v.contains(value)
}

/** An example of a Boolean goal predicate: the values of its attributes and whether it is a positive example. */
final case class GoalExample(attributes: Map[String, String], goal: Boolean)

object GoalExample {

  /** The examples of a data set, positive when their target has the given value. */
  def fromDataSet(dataSet: DataSet, positive: String): List[GoalExample] =
    dataSet.examples.map { e =>
      GoalExample(e.filter { case (a, _) => dataSet.attributes.contains(a) }, e.get(dataSet.target).contains(positive))
    }
}

/** The predictions of a hypothesis on the examples, and the false positives and negatives of section 19.1 (3rd
  * edition; not in the 4th edition).
  */
object Hypotheses {

  def conjunctionValue(e: GoalExample, d: Conjunction): Boolean =
    d.forall { case (a, test) => test.holds(e.attributes.get(a)) }

  /** The value that the hypothesis predicts for the example. */
  def guessValue(e: GoalExample, h: Hypothesis): Boolean = h.exists(d => conjunctionValue(e, d))

  def isConsistent(e: GoalExample, h: Hypothesis): Boolean = e.goal == guessValue(e, h)

  def falsePositive(e: GoalExample, h: Hypothesis): Boolean = guessValue(e, h) && !e.goal

  def falseNegative(e: GoalExample, h: Hypothesis): Boolean = e.goal && !guessValue(e, h)

  def consistentWithAll(examples: List[GoalExample], h: Hypothesis): Boolean = examples.forall(isConsistent(_, h))

  /** The nonempty subsets of the distinct elements of xs, by increasing size. */
  def nonEmptySubsets[A](xs: List[A]): List[List[A]] = (1 to xs.size).toList.flatMap(n => xs.combinations(n).toList)
}
