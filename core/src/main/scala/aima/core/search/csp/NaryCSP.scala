package aima.core.search.csp

/** A constraint of any arity: the condition on the values of the variables of its scope, in the order of the scope.
  *
  * Section 6.1 (3rd edition; 6.1 in the 4th edition), with the n-ary constraints of aima-python's csp.py
  * (Constraint), taken from Poole and Mackworth, Artificial Intelligence: Foundations of Computational Agents.
  *
  * @author Donato Meoli
  */
final case class Constraint[Var, Value](scope: List[Var], condition: List[Value] => Boolean, name: String) {

  /** The value of the constraint in an assignment of all the variables of its scope. */
  def holds(assignment: Map[Var, Value]): Boolean = condition(scope.map(assignment))

  override def toString: String = s"$name(${scope.mkString(", ")})"
}

object Constraint {

  /** All the values are different. */
  def allDiff[Var, Value](scope: List[Var]): Constraint[Var, Value] =
    Constraint[Var, Value](scope, values => values.distinct.size == values.size, "allDiff")

  /** The values sum to n. */
  def sum[Var](scope: List[Var], n: Int): Constraint[Var, Int] =
    Constraint[Var, Int](scope, _.sum == n, s"$n==sum")

  /** The value of the variable is value. */
  def isValue[Var, Value](variable: Var, value: Value): Constraint[Var, Value] =
    Constraint[Var, Value](List(variable), _ == List(value), s"$value==")

  /** The value of the variable is not value. */
  def notValue[Var, Value](variable: Var, value: Value): Constraint[Var, Value] =
    Constraint[Var, Value](List(variable), _ != List(value), s"$value!=")

  /** The two values are adjacent numbers. */
  def adjacent[Var](x: Var, y: Var): Constraint[Var, Int] =
    Constraint[Var, Int](List(x, y), { case List(a, b) => math.abs(a - b) == 1; case _ => false }, "adjacent")

  /** The letters, concatenated, form one of the words. */
  def isWord[Var](scope: List[Var], words: Set[String]): Constraint[Var, String] =
    Constraint[Var, String](scope, letters => words.contains(letters.mkString), "isWord")

  /** The two words meet at the positions p1 of the first and p2 of the second. */
  def meetAt[Var](w1: Var, w2: Var, p1: Int, p2: Int): Constraint[Var, String] =
    Constraint[Var, String](
      List(w1, w2),
      {
        case List(a, b) => p1 < a.length && p2 < b.length && a(p1) == b(p2)
        case _          => false
      },
      s"meetAt($p1,$p2)"
    )
}

/** A constraint satisfaction problem with constraints of any arity: the variables (in the order in which the solvers
  * consider them), the domain of each variable and the constraints.
  *
  * Section 6.1 (3rd edition; 6.1 in the 4th edition); aima-python's csp.py (NaryCSP).
  */
final case class NaryCSP[Var, Value](
    variables: List[Var],
    domains: Map[Var, List[Value]],
    constraints: List[Constraint[Var, Value]]
) {

  /** The constraints on each variable. */
  lazy val constraintsOf: Map[Var, List[Constraint[Var, Value]]] =
    variables.map(v => v -> constraints.filter(_.scope.contains(v))).toMap

  def domainOf(variable: Var): List[Value] = domains.getOrElse(variable, Nil)

  /** Whether every constraint whose scope is all assigned holds in the assignment. */
  def isConsistent(assignment: Map[Var, Value]): Boolean =
    constraints.forall(c => !c.scope.forall(assignment.contains) || c.holds(assignment))

  /** Whether the assignment is complete and consistent. */
  def isSolution(assignment: Map[Var, Value]): Boolean =
    variables.forall(assignment.contains) && isConsistent(assignment)
}

object NaryCSP {

  /** The CSP with the variables in the order of the domains. */
  def apply[Var, Value](
      domains: List[(Var, List[Value])],
      constraints: List[Constraint[Var, Value]]
  ): NaryCSP[Var, Value] = NaryCSP(domains.map(_._1), domains.toMap, constraints)
}
