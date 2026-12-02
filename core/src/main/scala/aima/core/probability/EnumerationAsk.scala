package aima.core.probability

/**
  * <pre>
  * function ENUMERATION-ASK(X, e, bn) returns a distribution over X
  *   inputs: X, the query variable
  *           e, observed values for variables E
  *           bn, a Bayes net with variables vars
  *
  *   Q(X) &larr; a distribution over X, initially empty
  *   for each value x<sub>i</sub> of X do
  *     Q(x<sub>i</sub>) &larr; ENUMERATE-ALL(vars, e<sub>x<sub>i</sub></sub>)
  *       where e<sub>x<sub>i</sub></sub> is e extended with X = x<sub>i</sub>
  *   return NORMALIZE(Q(X))
  *
  * function ENUMERATE-ALL(vars, e) returns a real number
  *   if EMPTY?(vars) then return 1.0
  *   V &larr; FIRST(vars)
  *   if V is an evidence variable with value v in e
  *     then return P(v | parents(V)) &times; ENUMERATE-ALL(REST(vars), e)
  *     else return &sum;<sub>v</sub> P(v | parents(V)) &times; ENUMERATE-ALL(REST(vars), e<sub>v</sub>)
  *       where e<sub>v</sub> is e extended with V = v
  * </pre>
  *
  * Figure 14.9 (3rd edition; 13.11 in the 4th edition).
  *
  * The variables are enumerated in the topological order of the nodes of the network. When X is itself in e, the
  * extension of e with a value of X other than the observed one is contradictory and gets weight 0, so that the
  * answer puts all the probability on the observed value.
  *
  * @author Donato Meoli
  */
object EnumerationAsk {

  def apply[V](x: RandomVariable[V], e: Event[V], bn: BayesNet[V]): Distribution[V] =
    Distribution.normalize(x.domain.map { xi =>
      (xi, if (e.get(x).exists(_ != xi)) 0.0 else enumerateAll(bn.nodes, e.updated(x, xi)))
    }.toMap)

  def enumerateAll[V](nodes: List[BayesNode[V]], e: Event[V]): Double = nodes match {
    case Nil => 1.0
    case node :: rest =>
      e.get(node.variable) match {
        case Some(v) => node.p(v, e) * enumerateAll(rest, e)
        case None =>
          node.variable.domain.map { v =>
            val ev = e.updated(node.variable, v)
            node.p(v, ev) * enumerateAll(rest, ev)
          }.sum
      }
  }

  /** The joint posterior P(variables | e), by enumeration: each assignment of the variables that are not in e,
    * extended with e, and its probability; an IllegalArgumentException if e has probability 0.
    */
  def jointAsk[V](variables: List[RandomVariable[V]], e: Event[V], bn: BayesNet[V]): List[(Event[V], Double)] = {
    val free     = variables.distinct.filterNot(e.contains)
    val weighted = Factor.assignments(free).map { row =>
      val event = e ++ free.zip(row)
      (event, enumerateAll(bn.nodes, event))
    }
    val total = weighted.map(_._2).sum
    if (total == 0.0) throw new IllegalArgumentException("the evidence has probability 0")
    weighted.map { case (event, w) => (event, w / total) }
  }
}
