package aima.core.learning

/** A data set of examples with discrete attributes: each example maps the name of every attribute, the target
  * included, to its value. The input attributes are those a hypothesis may test, and the target is the attribute
  * it predicts.
  *
  * Section 18.3 (3rd edition; 19.3 in the 4th edition).
  *
  * @author Donato Meoli
  */
final case class DataSet(
    examples: List[DataSet.Example],
    attributes: List[String],
    target: String,
    domains: Map[String, List[String]] = Map.empty
) {

  /** The values of an attribute, in the order in which they first appear among all the examples of the data set
    * (so that a subset of the examples still knows the values it misses, as the values of aima-python's DataSet).
    * The values of a data set built with [[withExamples]] are those of the data set it comes from, unless the
    * domains are given explicitly.
    */
  def values(attribute: String): List[String] =
    domains.getOrElse(attribute, examples.flatMap(_.get(attribute)).distinct)

  def targetValues: List[String] = values(target)

  /** The same data set with other examples (e.g., a subset of them), which keeps the values of every attribute. */
  def withExamples(newExamples: List[DataSet.Example]): DataSet =
    copy(examples = newExamples, domains = (attributes :+ target).map(a => (a, values(a))).toMap)
}

object DataSet {
  type Example    = Map[String, String]
  type Hypothesis = Example => String

  /** The fraction of the examples whose target the hypothesis gets wrong (0 when there are no examples). */
  def errorRate(h: Hypothesis, examples: List[Example], target: String): Double =
    if (examples.isEmpty) 0.0
    else examples.count(e => e.get(target).forall(_ != h(e))).toDouble / examples.size
}
