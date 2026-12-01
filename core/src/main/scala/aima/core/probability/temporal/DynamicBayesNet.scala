package aima.core.probability.temporal

import aima.core.probability.{BayesNet, BayesNode, Distribution, EliminationAsk, Event, RandomVariable}

/** A parent of a node of a slice of a dynamic Bayesian network: a variable of the same slice, or of the previous
  * slice if previous is true.
  *
  * @author Donato Meoli
  */
final case class SliceParent(name: String, previous: Boolean = false)

/** A node of the template of a slice: a variable, given by its name and domain, its parents and its conditional
  * probability table, from the values of the parents (in the order of `parents`) to the distribution of the
  * variable.
  */
final case class SliceNode[V](
    name: String,
    domain: List[V],
    parents: List[SliceParent],
    cpt: Map[List[V], Distribution[V]]
)

object SliceNode {

  /** A node of a Boolean variable, whose table gives P(variable = true) for each row of values of the parents. */
  def boolean(name: String, parents: List[SliceParent], pTrue: Map[List[Boolean], Double]): SliceNode[Boolean] =
    SliceNode(name, List(true, false), parents, pTrue.map { case (row, p) => (row, Map(true -> p, false -> (1.0 - p))) })
}

/** A dynamic Bayesian network of a stationary first-order Markov process: the prior network of the state variables
  * at slice 0, and the template of a slice t &ge; 1, with the transition nodes of the state variables (whose parents
  * may be in slice t &minus; 1) and the sensor nodes of the evidence variables. In each list the parents of a node in
  * the same slice must come before it.
  *
  * Section 15.5 (3rd edition; 14.5 in the 4th edition), after `DynamicBayesNet` of aima-python. The variable X of
  * slice t is named X_t, and [[unroll]] builds the Bayesian network of the slices 0, ..., t, which exact inference
  * can query: [[filter]] is P(X<sub>t</sub> | e<sub>1:t</sub>) by variable elimination on the unrolled network.
  */
final case class DynamicBayesNet[V](prior: List[SliceNode[V]], transition: List[SliceNode[V]], sensors: List[SliceNode[V]]) {

  private val domains: Map[String, List[V]] = (prior ++ transition ++ sensors).map(n => (n.name, n.domain)).toMap

  /** The variable X_t of slice t. */
  def variable(name: String, t: Int): RandomVariable[V] = RandomVariable(s"${name}_$t", domains(name))

  private def node(template: SliceNode[V], t: Int): BayesNode[V] =
    BayesNode(
      variable(template.name, t),
      template.parents.map(p => variable(p.name, if (p.previous) t - 1 else t)),
      template.cpt
    )

  /** The Bayesian network of the slices 0, ..., steps, with the evidence variables in the slices 1, ..., steps. */
  def unroll(steps: Int): BayesNet[V] =
    BayesNet(prior.map(node(_, 0)) ++ (1 to steps).toList.flatMap(t => (transition ++ sensors).map(node(_, t))))

  /** P(query<sub>t</sub> | e<sub>1:t</sub>), where t is the number of steps of the evidence, which maps the names of
    * the evidence variables of each step to their values.
    */
  def filter(evidence: List[Map[String, V]], query: String): Distribution[V] = {
    val steps = evidence.size
    val e: Event[V] = evidence.zipWithIndex.flatMap {
      case (observation, i) => observation.map { case (name, value) => (variable(name, i + 1), value) }
    }.toMap
    EliminationAsk(variable(query, steps), e, unroll(steps))
  }
}

object DynamicBayesNet {

  /** The umbrella world of figure 15.2 (3rd edition; 14.2 in the 4th edition) as a dynamic Bayesian network. */
  val umbrella: DynamicBayesNet[Boolean] = DynamicBayesNet(
    List(SliceNode.boolean("Rain", Nil, Map(List.empty[Boolean] -> 0.5))),
    List(SliceNode.boolean("Rain", List(SliceParent("Rain", previous = true)), Map(List(true) -> 0.7, List(false) -> 0.3))),
    List(SliceNode.boolean("Umbrella", List(SliceParent("Rain")), Map(List(true) -> 0.9, List(false) -> 0.2)))
  )
}
