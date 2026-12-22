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
  *
  * Another elimination order can be given as the list of the hidden variables: then the factors of all the
  * variables are made first, and the hidden variables are summed out in that order (the product, then the sum, of
  * section 13.3.2 of the 4th edition). [[EliminationAsk.trace]] also returns, for each elimination in turn, the
  * variable summed out and the scope of the factor that summing it out creates.
  */
object EliminationAsk {

  /** A variable summed out and the variables of the factor that summing it out creates. */
  type Step[V] = (RandomVariable[V], Set[RandomVariable[V]])

  def apply[V](x: RandomVariable[V], e: Event[V], bn: BayesNet[V]): Distribution[V] = trace(x, e, bn)._1

  def apply[V](x: RandomVariable[V], e: Event[V], bn: BayesNet[V], order: List[RandomVariable[V]]): Distribution[V] =
    trace(x, e, bn, Some(order))._1

  /** P(X | e) as [[EliminationAsk.apply]] computes it, with the eliminations in the given order (by default the
    * reverse of the topological order) and the steps of the elimination, in the order in which they are made.
    */
  def trace[V](
      x: RandomVariable[V],
      e: Event[V],
      bn: BayesNet[V],
      order: Option[List[RandomVariable[V]]] = None
  ): (Distribution[V], List[Step[V]]) = {
    def hidden(variable: RandomVariable[V]): Boolean = variable != x && !e.contains(variable)
    type State = (List[Factor[V]], List[Step[V]])
    def eliminate(acc: State, variable: RandomVariable[V]): State = {
      val summed = sumOut(variable, acc._1)
      (summed, (variable, summed.head.variables.toSet) :: acc._2)
    }
    val (factors, steps) = order match {
      case None =>
        bn.nodes.reverse.foldLeft[State]((Nil, Nil)) {
          case ((fs, ss), node) =>
            val extended = makeFactor(node, e) :: fs
            if (hidden(node.variable)) eliminate((extended, ss), node.variable) else (extended, ss)
        }
      case Some(vars) =>
        val toEliminate = bn.variables.filter(hidden)
        require(
          vars.size == toEliminate.size && vars.toSet == toEliminate.toSet,
          s"the order must list each hidden variable once: ${toEliminate.map(_.name).mkString(", ")}"
        )
        vars.foldLeft[State]((bn.nodes.map(makeFactor(_, e)), Nil))(eliminate)
    }
    val product = pointwiseProduct(factors)
    val distribution = Distribution.normalize(x.domain.map { v =>
      (v, if (e.get(x).exists(_ != v)) 0.0 else product.value(Map(x -> v)))
    }.toMap)
    (distribution, steps.reverse)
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
