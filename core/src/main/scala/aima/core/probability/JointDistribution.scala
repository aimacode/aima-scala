package aima.core.probability

/** A full joint probability distribution over some random variables: a table from the values of the variables (in
  * the order of `variables`) to their probability, where a missing row has probability 0.
  *
  * Section 13.3 (3rd edition; 12.3 in the 4th edition), after `JointProbDist`, `enumerate_joint_ask` and
  * `is_independent` of aima-python.
  *
  * @author Donato Meoli
  */
final case class JointDistribution[V](variables: List[RandomVariable[V]], table: Map[List[V], Double]) {

  /** P(e), the sum of the rows consistent with the event, which assigns values to some of the variables. */
  def p(e: Event[V]): Double =
    table.toList.collect {
      case (row, probability) if variables.zip(row).forall { case (v, value) => e.get(v).forall(_ == value) } =>
        probability
    }.sum

  /** The sum of the rows consistent with e, enumerating the values of the remaining variables, which must be the
    * variables not assigned by e.
    */
  def enumerateJoint(remaining: List[RandomVariable[V]], e: Event[V]): Double = remaining match {
    case Nil       => table.getOrElse(variables.map(e), 0.0)
    case y :: rest => y.domain.map(v => enumerateJoint(rest, e.updated(y, v))).sum
  }

  /** P(X | e) = &alpha; P(X, e) = &alpha; &sum;<sub>y</sub> P(X, e, y), the sum over the values y of the hidden
    * variables Y (equation 13.9 of the 3rd edition; 12.9 in the 4th edition). When X is in e, the event e
    * extended with any other value of X is contradictory, so the answer is the point mass on the observed value.
    */
  def ask(x: RandomVariable[V], e: Event[V]): Distribution[V] = {
    val hidden = variables.filterNot(v => v == x || e.contains(v))
    Distribution.normalize(x.domain.map { xi =>
      (xi, if (e.get(x).exists(_ != xi)) 0.0 else enumerateJoint(hidden, e.updated(x, xi)))
    }.toMap)
  }

  /** Whether every variable of the list is independent of the others, i.e., P(X | e) = P(X) for every
    * assignment e of the others with nonzero probability (equation 13.11 of the 3rd edition; 12.11 in the 4th
    * edition), up to the tolerance.
    */
  def isIndependent(vs: List[RandomVariable[V]], tolerance: Double = 1e-9): Boolean =
    vs.forall { v =>
      val marginal = ask(v, Map.empty[RandomVariable[V], V])
      val others   = vs.filterNot(_ == v)
      Factor.assignments(others).forall { row =>
        val e: Event[V] = others.zip(row).toMap
        p(e) == 0.0 || {
          val conditional = ask(v, e)
          v.domain.forall(x => math.abs(conditional(x) - marginal(x)) <= tolerance)
        }
      }
    }
}

/** The full joint distribution of the dentist domain, over Toothache, Catch and Cavity.
  *
  * Figure 13.3 (3rd edition; 12.3 in the 4th edition).
  */
object DentistDomain {
  val toothache: RandomVariable[Boolean] = RandomVariable.boolean("Toothache")
  val catchVariable: RandomVariable[Boolean] = RandomVariable.boolean("Catch")
  val cavity: RandomVariable[Boolean] = RandomVariable.boolean("Cavity")

  val joint: JointDistribution[Boolean] = JointDistribution(
    List(toothache, catchVariable, cavity),
    Map(
      List(true, true, true)    -> 0.108,
      List(true, false, true)   -> 0.012,
      List(false, true, true)   -> 0.072,
      List(false, false, true)  -> 0.008,
      List(true, true, false)   -> 0.016,
      List(true, false, false)  -> 0.064,
      List(false, true, false)  -> 0.144,
      List(false, false, false) -> 0.576
    )
  )
}
