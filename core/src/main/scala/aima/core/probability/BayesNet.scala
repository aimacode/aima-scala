package aima.core.probability

import scala.annotation.tailrec
import scala.util.Random

/** A random variable with a name and a finite domain; the order of the domain is the order in which the algorithms
  * enumerate and sample its values.
  *
  * @author Donato Meoli
  */
final case class RandomVariable[V](name: String, domain: List[V])

object RandomVariable {
  def boolean(name: String): RandomVariable[Boolean] = RandomVariable(name, List(true, false))
}

/** A node of a Bayesian network: a variable, its parents and its conditional probability table, which maps the values
  * of the parents (in the order of `parents`) to the distribution of the variable.
  */
final case class BayesNode[V](
    variable: RandomVariable[V],
    parents: List[RandomVariable[V]],
    cpt: Map[List[V], Distribution[V]]
) {

  /** P(variable = value | parents(variable)), with the parents taking their values from event. */
  def p(value: V, event: Event[V]): Double = cpt(parents.map(event)).getOrElse(value, 0.0)

  /** A random sample from P(variable | parents(variable)), with the parents taking their values from event. */
  def sample(event: Event[V], random: Random): V =
    Distribution.sample(variable.domain.map(value => (value, p(value, event))), random)
}

object BayesNode {

  /** A node of a Boolean variable, whose table gives P(variable = true) for each row of values of the parents. */
  def boolean(
      variable: RandomVariable[Boolean],
      parents: List[RandomVariable[Boolean]],
      pTrue: Map[List[Boolean], Double]
  ): BayesNode[Boolean] =
    BayesNode(variable, parents, pTrue.map { case (row, pt) => (row, Map(true -> pt, false -> (1.0 - pt))) })
}

/** A Bayesian network, with the nodes in topological order (the parents of a node come before it). */
final case class BayesNet[V](nodes: List[BayesNode[V]]) {
  val variables: List[RandomVariable[V]] = nodes.map(_.variable)

  private val byVariable: Map[RandomVariable[V], BayesNode[V]] = nodes.map(n => (n.variable, n)).toMap

  def node(variable: RandomVariable[V]): BayesNode[V] = byVariable(variable)

  def children(variable: RandomVariable[V]): List[BayesNode[V]] = nodes.filter(_.parents.contains(variable))
}

object Distribution {

  /** The distribution proportional to the given weights (NORMALIZE in the book). The book does not define it when
    * the weights sum to 0, i.e., for evidence of probability 0 or for a sampler that kept no sample consistent with
    * the evidence: there, as in aima-python, it throws an IllegalArgumentException instead of returning a
    * distribution of NaN. Without values the distribution is empty.
    */
  def normalize[V](weights: Map[V, Double]): Distribution[V] = {
    val total = weights.values.sum
    if (weights.nonEmpty && total == 0.0)
      throw new IllegalArgumentException(
        "cannot normalize weights that sum to 0: the evidence has probability 0, or no sample is consistent with it"
      )
    weights.map { case (value, w) => (value, w / total) }
  }

  /** A value drawn with probability proportional to its weight, in the order of the list. */
  def sample[V](weighted: List[(V, Double)], random: Random): V = {
    @tailrec def pick(rest: List[(V, Double)], r: Double): V = rest match {
      case (value, _) :: Nil  => value
      case (value, w) :: tail => if (r < w) value else pick(tail, r - w)
      case Nil                => throw new IllegalArgumentException("cannot sample from an empty distribution")
    }
    pick(weighted, random.nextDouble() * weighted.map(_._2).sum)
  }
}

/** The two networks of the chapter: the burglary network of figure 14.2 (3rd edition; 13.2 in the 4th edition) and
  * the sprinkler network of figure 14.12 (3rd edition; 13.15 in the 4th edition).
  */
object BayesNetExamples {
  val burglary: RandomVariable[Boolean]   = RandomVariable.boolean("Burglary")
  val earthquake: RandomVariable[Boolean] = RandomVariable.boolean("Earthquake")
  val alarm: RandomVariable[Boolean]      = RandomVariable.boolean("Alarm")
  val johnCalls: RandomVariable[Boolean]  = RandomVariable.boolean("JohnCalls")
  val maryCalls: RandomVariable[Boolean]  = RandomVariable.boolean("MaryCalls")

  val burglaryNetwork: BayesNet[Boolean] = BayesNet(
    List(
      BayesNode.boolean(burglary, Nil, Map(List.empty[Boolean] -> 0.001)),
      BayesNode.boolean(earthquake, Nil, Map(List.empty[Boolean] -> 0.002)),
      BayesNode.boolean(
        alarm,
        List(burglary, earthquake),
        Map(List(true, true) -> 0.95, List(true, false) -> 0.94, List(false, true) -> 0.29, List(false, false) -> 0.001)
      ),
      BayesNode.boolean(johnCalls, List(alarm), Map(List(true) -> 0.90, List(false) -> 0.05)),
      BayesNode.boolean(maryCalls, List(alarm), Map(List(true) -> 0.70, List(false) -> 0.01))
    )
  )

  val cloudy: RandomVariable[Boolean]    = RandomVariable.boolean("Cloudy")
  val sprinkler: RandomVariable[Boolean] = RandomVariable.boolean("Sprinkler")
  val rain: RandomVariable[Boolean]      = RandomVariable.boolean("Rain")
  val wetGrass: RandomVariable[Boolean]  = RandomVariable.boolean("WetGrass")

  val sprinklerNetwork: BayesNet[Boolean] = BayesNet(
    List(
      BayesNode.boolean(cloudy, Nil, Map(List.empty[Boolean] -> 0.5)),
      BayesNode.boolean(sprinkler, List(cloudy), Map(List(true) -> 0.1, List(false) -> 0.5)),
      BayesNode.boolean(rain, List(cloudy), Map(List(true) -> 0.8, List(false) -> 0.2)),
      BayesNode.boolean(
        wetGrass,
        List(sprinkler, rain),
        Map(List(true, true) -> 0.99, List(true, false) -> 0.90, List(false, true) -> 0.90, List(false, false) -> 0.0)
      )
    )
  )
}
