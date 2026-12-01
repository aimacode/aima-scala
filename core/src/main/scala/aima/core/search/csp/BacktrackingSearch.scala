package aima.core.search.csp

import scala.collection.immutable.Queue

/**
  * <pre>
  * function BACKTRACKING-SEARCH(csp) returns a solution or failure
  *   return BACKTRACK(csp, {})
  *
  * function BACKTRACK(csp, assignment) returns a solution or failure
  *   if assignment is complete then return assignment
  *   var &larr; SELECT-UNASSIGNED-VARIABLE(csp, assignment)
  *   for each value in ORDER-DOMAIN-VALUES(csp, var, assignment) do
  *     if value is consistent with assignment then
  *       add {var = value} to assignment
  *       inferences &larr; INFERENCE(csp, var, assignment)
  *       if inferences &ne; failure then
  *         add inferences to csp
  *         result &larr; BACKTRACK(csp, assignment)
  *         if result &ne; failure then return result
  *         remove inferences from csp
  *       remove {var = value} from assignment
  *   return failure
  * </pre>
  *
  * Figure 6.5 (3rd edition; 6.5 in the 4th edition).
  *
  * The CSP and the assignment are immutable, so INFERENCE returns the CSP with the inferred domains (or None for
  * failure), and removing the inferences and {var = value} amounts to going on with the previous CSP and assignment.
  * The functions below give the heuristics of section 6.3.1 (minimum remaining values, degree, least constraining
  * value) and the inferences of section 6.3.2 (forward checking, maintaining arc consistency).
  *
  * @author Donato Meoli
  */
object BacktrackingSearch {

  type SelectUnassignedVariable[Var, Value] = (CSP[Var, Value], Map[Var, Value]) => Var
  type OrderDomainValues[Var, Value]        = (CSP[Var, Value], Var, Map[Var, Value]) => List[Value]
  type Inference[Var, Value]                = (CSP[Var, Value], Var, Map[Var, Value]) => Option[CSP[Var, Value]]

  def apply[Var, Value](csp: CSP[Var, Value]): Option[Map[Var, Value]] =
    apply(csp, firstUnassignedVariable[Var, Value], domainOrder[Var, Value], noInference[Var, Value])

  def apply[Var, Value](
      csp: CSP[Var, Value],
      selectUnassignedVariable: SelectUnassignedVariable[Var, Value],
      orderDomainValues: OrderDomainValues[Var, Value],
      inference: Inference[Var, Value]
  ): Option[Map[Var, Value]] = {
    def backtrack(current: CSP[Var, Value], assignment: Map[Var, Value]): Option[Map[Var, Value]] =
      if (current.variables.forall(assignment.contains)) Some(assignment)
      else {
        val variable = selectUnassignedVariable(current, assignment)
        orderDomainValues(current, variable, assignment).iterator
          .filter(value => current.isConsistent(variable, value, assignment))
          .map { value =>
            val extended = assignment.updated(variable, value)
            inference(current, variable, extended).flatMap(inferred => backtrack(inferred, extended))
          }
          .collectFirst { case Some(result) => result }
      }

    backtrack(csp, Map.empty[Var, Value])
  }

  private def unassigned[Var, Value](csp: CSP[Var, Value], assignment: Map[Var, Value]): List[Var] =
    csp.variables.filterNot(assignment.contains)

  private def legalValues[Var, Value](csp: CSP[Var, Value], variable: Var, assignment: Map[Var, Value]): Int =
    csp.domainOf(variable).count(value => csp.isConsistent(variable, value, assignment))

  /** The first unassigned variable, in the order of csp.variables. */
  def firstUnassignedVariable[Var, Value]: SelectUnassignedVariable[Var, Value] =
    (csp, assignment) => unassigned(csp, assignment).head

  /** The minimum-remaining-values heuristic, with the degree heuristic (the most constraints on other unassigned
    * variables) to break ties.
    */
  def minimumRemainingValues[Var, Value]: SelectUnassignedVariable[Var, Value] =
    (csp, assignment) =>
      unassigned(csp, assignment).minBy { variable =>
        (legalValues(csp, variable, assignment), -csp.neighborsOf(variable).count(n => !assignment.contains(n)))
      }

  /** The values in the order of the domain. */
  def domainOrder[Var, Value]: OrderDomainValues[Var, Value] =
    (csp, variable, _) => csp.domainOf(variable)

  /** The least-constraining-value heuristic: first the values that rule out the fewest values of the unassigned
    * neighbors.
    */
  def leastConstrainingValue[Var, Value]: OrderDomainValues[Var, Value] =
    (csp, variable, assignment) =>
      csp.domainOf(variable).sortBy { value =>
        csp
          .neighborsOf(variable)
          .filterNot(assignment.contains)
          .map(n => csp.domainOf(n).count(v => !csp.constraint(variable, value, n, v)))
          .sum
      }

  def noInference[Var, Value]: Inference[Var, Value] = (csp, _, _) => Some(csp)

  /** Forward checking: delete from the domains of the unassigned neighbors the values inconsistent with var. */
  def forwardChecking[Var, Value]: Inference[Var, Value] =
    (csp, variable, assignment) => {
      val value = assignment(variable)
      csp.neighborsOf(variable).filterNot(assignment.contains).foldLeft(Option(csp)) { (acc, n) =>
        acc.flatMap { current =>
          val kept = current.domainOf(n).filter(v => current.constraint(variable, value, n, v))
          if (kept.isEmpty) None else Some(current.withDomain(n, kept))
        }
      }
    }

  /** Maintaining arc consistency: AC-3 from the arcs (X<sub>j</sub>, var), with var reduced to its value. */
  def maintainingArcConsistency[Var, Value]: Inference[Var, Value] =
    (csp, variable, assignment) =>
      AC3(
        csp.withDomain(variable, List(assignment(variable))),
        Queue.from(csp.neighborsOf(variable).map(n => (n, variable)))
      )

  /** Maintaining arc consistency with another propagation from the arcs (X<sub>j</sub>, var), such as AC-3b or AC-4
    * (aima-python's mac, whose default is AC-3b).
    */
  def maintainingArcConsistencyWith[Var, Value](
      propagation: (CSP[Var, Value], List[(Var, Var)]) => Option[CSP[Var, Value]]
  ): Inference[Var, Value] =
    (csp, variable, assignment) =>
      propagation(
        csp.withDomain(variable, List(assignment(variable))),
        csp.neighborsOf(variable).map(n => (n, variable))
      )
}
