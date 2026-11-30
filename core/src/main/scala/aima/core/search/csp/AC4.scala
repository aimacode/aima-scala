package aima.core.search.csp

import scala.annotation.tailrec

/** AC-4: arc consistency with a counter of the supports of each value, so that deleting a value only checks again
  * the values it supported.
  *
  * From aima-python's csp.py (AC4), after Mohr and Henderson, Arc and path consistency revisited (Artificial
  * Intelligence 28, 1986). The first phase visits each arc (X<sub>i</sub>, X<sub>j</sub>) once, counts the supports
  * in D<sub>j</sub> of each value x of D<sub>i</sub>, records the values (X<sub>i</sub>, x) that each value
  * (X<sub>j</sub>, y) supports, and deletes the values with no support; the second phase propagates each deleted
  * value (X<sub>j</sub>, y) by decreasing the counters of the values it supported, deleting those left at zero.
  *
  * As for AC3, the CSP with the revised domains is returned in place of true, and None in place of false.
  *
  * @author Donato Meoli
  */
object AC4 {

  def apply[Var, Value](csp: CSP[Var, Value]): Option[CSP[Var, Value]] =
    apply(csp, csp.arcs, AC3.noArcHeuristic[Var, Value])

  def apply[Var, Value](
      csp: CSP[Var, Value],
      arcs: List[(Var, Var)],
      arcHeuristic: AC3.ArcHeuristic[Var, Value]
  ): Option[CSP[Var, Value]] = {
    type Counter   = Map[(Var, Value, Var), Int]
    type Supported = Map[(Var, Value), Set[(Var, Value)]]

    @tailrec def initialize(
        current: CSP[Var, Value],
        queue: List[(Var, Var)],
        counter: Counter,
        supported: Supported,
        unsupported: List[(Var, Value)]
    ): Option[(CSP[Var, Value], Counter, Supported, List[(Var, Value)])] = queue match {
      case Nil => Some((current, counter, supported, unsupported))
      case (xi, xj) :: rest =>
        val di       = current.domainOf(xi)
        val supports = di.map(x => x -> current.domainOf(xj).filter(y => current.constraint(xi, x, xj, y)))
        val counted = supports.foldLeft(counter) {
          case (c, (x, ys)) => c.updated((xi, x, xj), c.getOrElse((xi, x, xj), 0) + ys.size)
        }
        val recorded = supports.foldLeft(supported) {
          case (s, (x, ys)) =>
            ys.foldLeft(s) { (acc, y) =>
              acc.updated((xj, y), acc.getOrElse((xj, y), Set.empty[(Var, Value)]) + (xi -> x))
            }
        }
        val deleted = di.filter(x => counted((xi, x, xj)) == 0)
        if (deleted.isEmpty) initialize(current, rest, counted, recorded, unsupported)
        else if (deleted.size == di.size) None
        else
          initialize(
            current.withDomain(xi, di.filterNot(deleted.contains)),
            rest,
            counted,
            recorded,
            deleted.map(x => (xi, x)) ++ unsupported
          )
    }

    @tailrec def propagate(
        current: CSP[Var, Value],
        counter: Counter,
        supported: Supported,
        unsupported: List[(Var, Value)]
    ): Option[CSP[Var, Value]] = unsupported match {
      case Nil => Some(current)
      case (xj, y) :: rest =>
        val dependents = supported.getOrElse((xj, y), Set.empty[(Var, Value)]).toList
        val step = dependents.foldLeft(Option((current, counter, rest))) {
          case (None, _) => None
          case (Some((c, cnt, queue)), (xi, x)) =>
            if (!c.domainOf(xi).contains(x)) Some((c, cnt, queue))
            else {
              val key = (xi, x, xj)
              val n   = cnt.getOrElse(key, 0) - 1
              if (n != 0) Some((c, cnt.updated(key, n), queue))
              else {
                val kept = c.domainOf(xi).filterNot(_ == x)
                if (kept.isEmpty) None else Some((c.withDomain(xi, kept), cnt.updated(key, 0), (xi, x) :: queue))
              }
            }
        }
        step match {
          case None                        => None
          case Some((next, nextCounter, q)) => propagate(next, nextCounter, supported, q)
        }
    }

    initialize(csp, arcHeuristic(csp, arcs.distinct), Map.empty, Map.empty, Nil).flatMap {
      case (current, counter, supported, unsupported) => propagate(current, counter, supported, unsupported)
    }
  }
}
