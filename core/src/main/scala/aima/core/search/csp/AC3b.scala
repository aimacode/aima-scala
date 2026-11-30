package aima.core.search.csp

import scala.annotation.tailrec

/** AC-3<sub>b</sub>: AC-3 (figure 6.3) with double-support checks, which share the work of the arc
  * (X<sub>i</sub>, X<sub>j</sub>) with that of its reverse (X<sub>j</sub>, X<sub>i</sub>).
  *
  * From aima-python's csp.py (AC3b), after Gent, MacIntyre, Prosser, Shaw and Walsh, The constrainedness of arc
  * consistency (CP 1997), and van Dongen, AC-3<sub>d</sub>, an efficient arc-consistency algorithm with a low
  * space-complexity (CP 2002). When the arc (X<sub>i</sub>, X<sub>j</sub>) is popped, PARTITION finds the values of
  * D<sub>i</sub> supported by X<sub>j</sub>, trying first the values of D<sub>j</sub> not yet known to be supported
  * (a double-support check, which also gives a support to the value of D<sub>j</sub>); if the reverse arc is in the
  * queue, it is removed and revised at once, checking only the values of D<sub>j</sub> left without support.
  *
  * As for AC3, the CSP with the revised domains is returned in place of true, and None in place of false; the queue
  * holds each arc once.
  *
  * @author Donato Meoli
  */
object AC3b {

  def apply[Var, Value](csp: CSP[Var, Value]): Option[CSP[Var, Value]] =
    apply(csp, csp.arcs, AC3.noArcHeuristic[Var, Value])

  def apply[Var, Value](
      csp: CSP[Var, Value],
      arcs: List[(Var, Var)],
      arcHeuristic: AC3.ArcHeuristic[Var, Value]
  ): Option[CSP[Var, Value]] = {
    type Arcs = (List[(Var, Var)], Set[(Var, Var)]) // the queue, and the set of its arcs

    def enqueue(queue: Arcs, added: List[(Var, Var)]): Arcs = {
      val fresh = added.distinct.filterNot(queue._2)
      (queue._1 ++ fresh, queue._2 ++ fresh)
    }

    @tailrec def loop(current: CSP[Var, Value], queue: Arcs): Option[CSP[Var, Value]] = queue._1 match {
      case Nil => Some(current)
      case (xi, xj) :: tail =>
        val rest            = (tail, queue._2 - ((xi, xj)))
        val (siP, sjP, sjU) = partition(current, xi, xj)
        if (siP.isEmpty) None
        else {
          val di       = current.domainOf(xi)
          val revisedI = di.size != siP.size
          val afterI   = if (revisedI) current.withDomain(xi, di.filter(siP)) else current
          val queueI =
            if (revisedI) enqueue(rest, afterI.neighborsOf(xi).filter(_ != xj).map(xk => (xk, xi))) else rest
          if (!queueI._2.contains((xj, xi))) loop(afterI, queueI)
          else {
            val withoutReverse = (queueI._1.filterNot(_ == ((xj, xi))), queueI._2 - ((xj, xi)))
            // the values of D_j supported by X_i: those of Sj_p, and those of Sj_u with a support in Si_p
            val supportedJ = sjP ++ sjU.filter(vj => siP.exists(vi => afterI.constraint(xj, vj, xi, vi)))
            val dj         = afterI.domainOf(xj)
            if (supportedJ.size == dj.size) loop(afterI, withoutReverse)
            else {
              val keptJ = dj.filter(supportedJ)
              if (keptJ.isEmpty) None
              else {
                val afterJ = afterI.withDomain(xj, keptJ)
                loop(afterJ, enqueue(withoutReverse, afterJ.neighborsOf(xj).filter(_ != xi).map(xk => (xk, xj))))
              }
            }
          }
        }
    }

    val initial = arcHeuristic(csp, arcs.distinct)
    loop(csp, (initial, initial.toSet))
  }

  /** PARTITION(X<sub>i</sub>, X<sub>j</sub>): the values of D<sub>i</sub> supported by X<sub>j</sub>
    * (Si<sub>p</sub>), the values of D<sub>j</sub> found to be supported by X<sub>i</sub> on the way
    * (Sj<sub>p</sub>), and the other values of D<sub>j</sub>, not yet known to be supported (Sj<sub>u</sub>).
    */
  def partition[Var, Value](csp: CSP[Var, Value], xi: Var, xj: Var): (Set[Value], Set[Value], List[Value]) = {
    val dj = csp.domainOf(xj)
    val (siP, sjP) = csp.domainOf(xi).foldLeft((Set.empty[Value], Set.empty[Value])) {
      case ((si, sj), vi) =>
        // a double-support check first, among the values of D_j not yet supported ...
        dj.find(vj => !sj.contains(vj) && csp.constraint(xi, vi, xj, vj)) match {
          case Some(vj) => (si + vi, sj + vj)
          case None =>
            // ... and only then a single-support check among those already supported
            if (dj.exists(vj => sj.contains(vj) && csp.constraint(xi, vi, xj, vj))) (si + vi, sj) else (si, sj)
        }
    }
    (siP, sjP, dj.filterNot(sjP))
  }
}
