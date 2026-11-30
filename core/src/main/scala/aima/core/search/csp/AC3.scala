package aima.core.search.csp

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/**
  * <pre>
  * function AC-3(csp) returns false if an inconsistency is found and true otherwise
  *   queue &larr; a queue of arcs, initially all the arcs in csp
  *
  *   while queue is not empty do
  *     (X<sub>i</sub>, X<sub>j</sub>) &larr; POP(queue)
  *     if REVISE(csp, X<sub>i</sub>, X<sub>j</sub>) then
  *       if size of D<sub>i</sub> = 0 then return false
  *       for each X<sub>k</sub> in X<sub>i</sub>.NEIGHBORS - {X<sub>j</sub>} do
  *         add (X<sub>k</sub>, X<sub>i</sub>) to queue
  *   return true
  *
  * function REVISE(csp, X<sub>i</sub>, X<sub>j</sub>) returns true iff we revise the domain of X<sub>i</sub>
  *   revised &larr; false
  *   for each x in D<sub>i</sub> do
  *     if no value y in D<sub>j</sub> allows (x,y) to satisfy the constraint between X<sub>i</sub> and X<sub>j</sub> then
  *       delete x from D<sub>i</sub>
  *       revised &larr; true
  *   return revised
  * </pre>
  *
  * Figure 6.3 (3rd edition; 6.3 in the 4th edition).
  *
  * The CSP is immutable, so AC-3 returns the CSP with the revised domains in place of true, and None in place of
  * false; REVISE returns the CSP with the revised domain of X<sub>i</sub>, or None if it deletes no value.
  */
object AC3 {

  def apply[Var, Value](csp: CSP[Var, Value]): Option[CSP[Var, Value]] = apply(csp, Queue.from(csp.arcs))

  /** AC-3 with an initial queue of arcs other than all the arcs in csp. */
  def apply[Var, Value](csp: CSP[Var, Value], queue: Queue[(Var, Var)]): Option[CSP[Var, Value]] = {
    @tailrec def loop(current: CSP[Var, Value], arcs: Queue[(Var, Var)]): Option[CSP[Var, Value]] =
      arcs.dequeueOption match {
        case None => Some(current)
        case Some(((xi, xj), rest)) =>
          revise(current, xi, xj) match {
            case None                                      => loop(current, rest)
            case Some(revised) if revised.domainOf(xi).isEmpty => None
            case Some(revised) =>
              loop(revised, rest.enqueueAll(revised.neighborsOf(xi).filter(_ != xj).map(xk => (xk, xi))))
          }
      }

    loop(csp, queue)
  }

  def revise[Var, Value](csp: CSP[Var, Value], xi: Var, xj: Var): Option[CSP[Var, Value]] = {
    val di = csp.domainOf(xi)
    val dj = csp.domainOf(xj)
    val kept = di.filter(x => dj.exists(y => csp.constraint(xi, x, xj, y)))
    if (kept.size == di.size) None else Some(csp.withDomain(xi, kept))
  }
}
