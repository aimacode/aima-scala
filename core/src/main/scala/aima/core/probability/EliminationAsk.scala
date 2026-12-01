package aima.core.probability

/** A factor of variable elimination: a table from the values of its variables (in the order of `variables`) to a
  * number.
  *
  * @author Donato Meoli
  */
final case class Factor[V](variables: List[RandomVariable[V]], table: Map[List[V], Double]) {

  /** The entry of the table for the values that event gives to the variables of the factor. */
  def value(event: Event[V]): Double = table(variables.map(event))

  def pointwiseProduct(other: Factor[V]): Factor[V] = {
    val vars = (variables ++ other.variables).distinct
    Factor(vars, Factor.assignments(vars).map { row =>
      val event = vars.zip(row).toMap
      (row, value(event) * other.value(event))
    }.toMap)
  }

  def sumOut(variable: RandomVariable[V]): Factor[V] = {
    val vars = variables.filterNot(_ == variable)
    Factor(vars, Factor.assignments(vars).map { row =>
      val event = vars.zip(row).toMap
      (row, variable.domain.map(v => value(event.updated(variable, v))).sum)
    }.toMap)
  }
}

object Factor {

  /** All the rows of values of the given variables. */
  def assignments[V](variables: List[RandomVariable[V]]): List[List[V]] =
    variables.foldRight(List(List.empty[V])) { (variable, rows) =>
      for {
        v   <- variable.domain
        row <- rows
      } yield v :: row
    }
}

/**
  * <pre>
  * function ELIMINATION-ASK(X, e, bn) returns a distribution over X
  *   inputs: X, the query variable
  *           e, observed values for variables E
  *           bn, a Bayesian network with variables vars
  *
  *   factors &larr; [ ]
  *   for each V in ORDER(vars) do
  *     factors &larr; [MAKE-FACTOR(V, e)] + factors
  *     if V is a hidden variable then factors &larr; SUM-OUT(V, factors)
  *   return NORMALIZE(POINTWISE-PRODUCT(factors))
  * </pre>
  *
  * Figure 14.11 (3rd edition; 13.13 in the 4th edition).
  *
  * ORDER is the reverse of the topological order of the nodes of the network. MAKE-FACTOR(V, e) has the variables
  * of V and of its parents that are not in e, and its entries are P(V | parents(V)) with e fixed. When X is itself
  * in e, its factors do not contain it, and the values of X other than the observed one get probability 0.
  */
object EliminationAsk {

  def apply[V](x: RandomVariable[V], e: Event[V], bn: BayesNet[V]): Distribution[V] = {
    val factors = bn.nodes.reverse.foldLeft(List.empty[Factor[V]]) { (fs, node) =>
      val extended = makeFactor(node, e) :: fs
      if (node.variable != x && !e.contains(node.variable)) sumOut(node.variable, extended) else extended
    }
    val product = pointwiseProduct(factors)
    Distribution.normalize(x.domain.map { v =>
      (v, if (e.get(x).exists(_ != v)) 0.0 else product.value(Map(x -> v)))
    }.toMap)
  }

  def makeFactor[V](node: BayesNode[V], e: Event[V]): Factor[V] = {
    val vars = (node.variable :: node.parents).filterNot(e.contains)
    Factor(vars, Factor.assignments(vars).map { row =>
      val event = e ++ vars.zip(row)
      (row, node.p(event(node.variable), event))
    }.toMap)
  }

  def pointwiseProduct[V](factors: List[Factor[V]]): Factor[V] =
    factors.foldLeft(Factor[V](Nil, Map(List.empty[V] -> 1.0)))(_ pointwiseProduct _)

  def sumOut[V](variable: RandomVariable[V], factors: List[Factor[V]]): List[Factor[V]] = {
    val (containing, others) = factors.partition(_.variables.contains(variable))
    pointwiseProduct(containing).sumOut(variable) :: others
  }
}
