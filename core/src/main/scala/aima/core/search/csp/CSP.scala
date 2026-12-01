package aima.core.search.csp

/** A binary constraint satisfaction problem: the variables, the domain of each variable, the neighbors of each
  * variable (those with which it shares a constraint), and the constraint function, which tells whether the value
  * a of variable A and the value b of variable B satisfy the constraint between A and B.
  *
  * Section 6.1 (3rd edition; 6.1 in the 4th edition).
  *
  * @author Donato Meoli
  */
final case class CSP[Var, Value](
    variables: List[Var],
    domains: Map[Var, List[Value]],
    neighbors: Map[Var, List[Var]],
    constraint: (Var, Value, Var, Value) => Boolean
) {
  def domainOf(variable: Var): List[Value] = domains.getOrElse(variable, Nil)

  def neighborsOf(variable: Var): List[Var] = neighbors.getOrElse(variable, Nil)

  def withDomain(variable: Var, domain: List[Value]): CSP[Var, Value] =
    copy(domains = domains.updated(variable, domain))

  /** All the arcs (X, Y), with Y a neighbor of X. */
  def arcs: List[(Var, Var)] = variables.flatMap(x => neighborsOf(x).map(y => (x, y)))

  /** The number of constraints that variable = value violates with the other variables of the assignment. */
  def conflicts(variable: Var, value: Value, assignment: Map[Var, Value]): Int =
    neighborsOf(variable).count(n => assignment.get(n).exists(v => !constraint(variable, value, n, v)))

  def isConsistent(variable: Var, value: Value, assignment: Map[Var, Value]): Boolean =
    conflicts(variable, value, assignment) == 0

  /** Whether the assignment is complete and consistent. */
  def isSolution(assignment: Map[Var, Value]): Boolean =
    variables.forall(v => assignment.get(v).exists(value => isConsistent(v, value, assignment)))
}
