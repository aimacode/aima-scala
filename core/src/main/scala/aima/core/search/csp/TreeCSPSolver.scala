package aima.core.search.csp

import scala.annotation.tailrec

/**
  * <pre>
  * function TREE-CSP-SOLVER(csp) returns a solution, or failure
  *   inputs: csp, a CSP with components X, D, C
  *
  *   n &larr; number of variables in X
  *   assignment &larr; an empty assignment
  *   root &larr; any variable in X
  *   X &larr; TOPOLOGICALSORT(X, root)
  *   for j = n down to 2 do
  *     MAKE-ARC-CONSISTENT(PARENT(X<sub>j</sub>), X<sub>j</sub>)
  *     if it cannot be made consistent then return failure
  *   for i = 1 to n do
  *     assignment[X<sub>i</sub>] &larr; any consistent value from D<sub>i</sub>
  *     if there is no consistent value then return failure
  *   return assignment
  * </pre>
  *
  * Figure 6.11 (3rd edition; 6.11 in the 4th edition).
  *
  * The constraint graph of the CSP must be a tree, or a forest: the topological sort starts a new tree from each
  * variable that the previous trees do not reach, and the root of each tree has no parent.
  *
  * @author Donato Meoli
  */
object TreeCSPSolver {

  def apply[Var, Value](csp: CSP[Var, Value]): Option[Map[Var, Value]] = {
    val (order, parent) = topologicalSort(csp)

    // MAKE-ARC-CONSISTENT(PARENT(Xj), Xj) deletes from the domain of the parent the values with no support in Xj
    val consistent = order.reverse.foldLeft(Option(csp)) { (acc, xj) =>
      acc.flatMap { current =>
        parent.get(xj) match {
          case None => Some(current)
          case Some(p) =>
            val revised = AC3.revise(current, p, xj).getOrElse(current)
            if (revised.domainOf(p).isEmpty) None else Some(revised)
        }
      }
    }

    consistent.flatMap { reduced =>
      order.foldLeft(Option(Map.empty[Var, Value])) { (acc, xi) =>
        acc.flatMap { assignment =>
          reduced
            .domainOf(xi)
            .find(x => parent.get(xi).forall(p => reduced.constraint(p, assignment(p), xi, x)))
            .map(assignment.updated(xi, _))
        }
      }
    }
  }

  /** The variables in an order where each one comes after its parent, and the parent of each variable but the roots,
    * from a depth-first visit of the constraint graph.
    */
  def topologicalSort[Var, Value](csp: CSP[Var, Value]): (List[Var], Map[Var, Var]) = {
    @tailrec def visit(
        stack: List[(Var, Option[Var])],
        visited: Set[Var],
        order: List[Var],
        parent: Map[Var, Var]
    ): (List[Var], Map[Var, Var]) = stack match {
      case Nil                                   => (order.reverse, parent)
      case (v, _) :: rest if visited.contains(v) => visit(rest, visited, order, parent)
      case (v, p) :: rest =>
        val children = csp.neighborsOf(v).filterNot(visited.contains).map(n => (n, Option(v)))
        visit(children ++ rest, visited + v, v :: order, p.fold(parent)(parent.updated(v, _)))
    }

    visit(csp.variables.map(v => (v, Option.empty[Var])), Set.empty[Var], Nil, Map.empty[Var, Var])
  }
}
