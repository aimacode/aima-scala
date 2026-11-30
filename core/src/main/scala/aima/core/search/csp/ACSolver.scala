package aima.core.search.csp

import scala.annotation.tailrec

/** Generalized arc consistency (GAC) on an n-ary CSP, and a solver that alternates it with domain splitting.
  *
  * Section 6.2.2 (3rd edition; 6.2.3 in the 4th edition) defines generalized arc consistency; the algorithms are
  * those of aima-python's csp.py (ACSolver), from Poole and Mackworth, Artificial Intelligence: Foundations of
  * Computational Agents (2nd edition, 2017), sections 4.5 (the generalized arc consistency algorithm) and 4.6
  * (domain splitting). An arc is a pair (X, c) of a variable and a constraint on it: it is consistent if each value
  * of the domain of X takes part in an assignment of the other variables of c, from their domains, that satisfies
  * c. GAC keeps a to-do list of arcs; when it deletes values from the domain of X it adds the arcs (Z, c') of the
  * other constraints c' on X, for the other variables Z of c'.
  *
  * @author Donato Meoli
  */
object ACSolver {

  type Arc[Var, Value]          = (Var, Constraint[Var, Value])
  type ArcHeuristic[Var, Value] = List[(Var, Constraint[Var, Value])] => List[(Var, Constraint[Var, Value])]

  /** The arcs in the order given: the to-do list is a FIFO queue (aima-python's no_heuristic). */
  def noHeuristic[Var, Value]: ArcHeuristic[Var, Value] = toDo => toDo

  /** First the arcs whose constraint has the smallest scope, ties in the order given (aima-python's sat_up). */
  def satUp[Var, Value]: ArcHeuristic[Var, Value] = toDo => toDo.sortBy(_._2.scope.size)

  /** All the arcs of the CSP, in the order of the constraints. */
  def allArcs[Var, Value](csp: NaryCSP[Var, Value]): List[Arc[Var, Value]] =
    csp.constraints.flatMap(c => c.scope.distinct.map(v => (v, c)))

  /** GAC from all the arcs of the CSP, with the sat-up heuristic. */
  def gac[Var, Value](csp: NaryCSP[Var, Value]): Option[Map[Var, List[Value]]] =
    gac(csp, csp.domains, allArcs(csp), satUp[Var, Value])

  /** GAC: the arc-consistent domains, or None if a domain becomes empty. The arc heuristic orders the to-do list
    * at the start and whenever arcs are added to it.
    */
  def gac[Var, Value](
      csp: NaryCSP[Var, Value],
      domains: Map[Var, List[Value]],
      toDo: List[Arc[Var, Value]],
      arcHeuristic: ArcHeuristic[Var, Value]
  ): Option[Map[Var, List[Value]]] = {
    @tailrec def loop(current: Map[Var, List[Value]], queue: List[Arc[Var, Value]]): Option[Map[Var, List[Value]]] =
      queue match {
        case Nil => Some(current)
        case (variable, constraint) :: rest =>
          val others    = constraint.scope.filter(_ != variable).distinct
          val domain    = current.getOrElse(variable, Nil)
          val newDomain = domain.filter(value => anyHolds(current, constraint, Map(variable -> value), others))
          if (newDomain.size == domain.size) loop(current, rest)
          else if (newDomain.isEmpty) None
          else {
            val added = newToDo(csp, variable, Some(constraint)).filterNot(rest.contains)
            loop(current.updated(variable, newDomain), if (added.isEmpty) rest else arcHeuristic(rest ++ added))
          }
      }

    loop(domains, arcHeuristic(toDo.distinct))
  }

  /** The arcs to check again after the domain of the variable changes because of the constraint (any constraint
    * if None): (Z, c') for each other constraint c' on the variable and each other variable Z of c'.
    */
  def newToDo[Var, Value](
      csp: NaryCSP[Var, Value],
      variable: Var,
      constraint: Option[Constraint[Var, Value]]
  ): List[Arc[Var, Value]] =
    for {
      c <- csp.constraintsOf.getOrElse(variable, Nil)
      if !constraint.contains(c)
      z <- c.scope.distinct
      if z != variable
    } yield (z, c)

  /** Whether the constraint holds for some extension of env with values, from their domains, of the other
    * variables.
    */
  def anyHolds[Var, Value](
      domains: Map[Var, List[Value]],
      constraint: Constraint[Var, Value],
      env: Map[Var, Value],
      otherVars: List[Var]
  ): Boolean = otherVars match {
    case Nil => constraint.holds(env)
    case v :: rest =>
      domains.getOrElse(v, Nil).exists(value => anyHolds(domains, constraint, env.updated(v, value), rest))
  }

  /** The domain split in two halves. */
  def partitionDomain[Value](domain: List[Value]): (List[Value], List[Value]) = domain.splitAt(domain.size / 2)

  /** Domain splitting: GAC, then, if some domain has more than one value, the search goes on with each half of the
    * domain of the first such variable in turn; a solution when every domain is left with one value.
    */
  def domainSplitting[Var, Value](csp: NaryCSP[Var, Value]): Option[Map[Var, Value]] =
    domainSplitting(csp, satUp[Var, Value])

  /** Domain splitting with the arc heuristic given. */
  def domainSplitting[Var, Value](
      csp: NaryCSP[Var, Value],
      arcHeuristic: ArcHeuristic[Var, Value]
  ): Option[Map[Var, Value]] = {
    def split(domains: Map[Var, List[Value]], toDo: List[Arc[Var, Value]]): Option[Map[Var, Value]] =
      gac(csp, domains, toDo, arcHeuristic).flatMap { reduced =>
        csp.variables.find(v => reduced.getOrElse(v, Nil).size > 1) match {
          case None => solution(csp, reduced)
          case Some(variable) =>
            val (half1, half2) = partitionDomain(reduced(variable))
            val next           = newToDo(csp, variable, None)
            split(reduced.updated(variable, half1), next).orElse(split(reduced.updated(variable, half2), next))
        }
      }

    split(csp.domains, allArcs(csp))
  }

  /** The assignment of the only value of each domain, if every domain has exactly one value. */
  def solution[Var, Value](csp: NaryCSP[Var, Value], domains: Map[Var, List[Value]]): Option[Map[Var, Value]] =
    if (csp.variables.forall(v => domains.getOrElse(v, Nil).size == 1))
      Some(csp.variables.map(v => v -> domains(v).head).toMap)
    else None
}

/** Arc consistency with domain splitting as a search problem: a state is a map of domains, its successors are the
  * arc-consistent domains obtained by splitting the domain of the first variable with more than one value, and a
  * goal leaves one value to each variable. The search is a depth-first tree search, which expands the successors
  * in the order of aima-python's depth_first_tree_search (the last one first).
  *
  * From aima-python's csp.py (ACSearchSolver, ac_search_solver), after Poole and Mackworth, Artificial
  * Intelligence: Foundations of Computational Agents (2nd edition, 2017), section 4.6.
  *
  * @author Donato Meoli
  */
object ACSearchSolver {

  /** The search with the sat_up arc heuristic. */
  def apply[Var, Value](csp: NaryCSP[Var, Value]): Option[Map[Var, Value]] = apply(csp, ACSolver.satUp[Var, Value])

  def apply[Var, Value](
      csp: NaryCSP[Var, Value],
      arcHeuristic: ACSolver.ArcHeuristic[Var, Value]
  ): Option[Map[Var, Value]] = {
    def successors(state: Map[Var, List[Value]]): List[Map[Var, List[Value]]] =
      csp.variables.find(v => state.getOrElse(v, Nil).size > 1) match {
        case None => Nil
        case Some(variable) =>
          val (half1, half2) = ACSolver.partitionDomain(state(variable))
          val toDo           = ACSolver.newToDo(csp, variable, None)
          List(half1, half2).flatMap(half => ACSolver.gac(csp, state.updated(variable, half), toDo, arcHeuristic))
      }

    @tailrec def depthFirst(stack: List[Map[Var, List[Value]]]): Option[Map[Var, Value]] = stack match {
      case Nil => None
      case state :: rest =>
        ACSolver.solution(csp, state) match {
          case Some(assignment) => Some(assignment)
          case None             => depthFirst(successors(state).reverse ++ rest)
        }
    }

    ACSolver.gac(csp, csp.domains, ACSolver.allArcs(csp), arcHeuristic).flatMap(domains => depthFirst(List(domains)))
  }
}
