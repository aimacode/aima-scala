package aima.core.logic.fol

import scala.annotation.tailrec

/**
  * The rule-based unification algorithm of Martelli and Montanari, An efficient unification algorithm (ACM
  * Transactions on Programming Languages and Systems, 1982), as in aima-python's logic.py (unify_mm), an alternative
  * to UNIFY of figure 9.1 (section 9.2.2). It rewrites a set of equations between terms with four rules until they
  * are in solved form, or fail:
  *
  *  - (a) an equation t = x, with t not a variable and x a variable, becomes x = t;
  *  - (b) an equation x = x is deleted;
  *  - (c) an equation f(s<sub>1</sub>, ..., s<sub>n</sub>) = f(t<sub>1</sub>, ..., t<sub>n</sub>) is replaced by
  *    s<sub>1</sub> = t<sub>1</sub>, ..., s<sub>n</sub> = t<sub>n</sub> (term reduction), and two different
  *    function or constant symbols fail;
  *  - (d) an equation x = t, with x a variable not occurring in t, eliminates x: it is applied to all the other
  *    equations, and x = t is solved (an occurrence of x in t fails).
  *
  * Unlike UNIFY, the result is in solved form: no bound variable occurs in the terms of the substitution.
  *
  * @author Donato Meoli
  */
object UnifyMM {

  def apply(x: Predicate, y: Predicate): Option[Substitution] =
    if (x.name == y.name && x.args.size == y.args.size) solve(x.args.zip(y.args), Map.empty) else None

  /** The most general unifier, in solved form, of two terms. */
  def terms(x: Term, y: Term): Option[Substitution] = solve(List(x -> y), Map.empty)

  /** The most general unifier, in solved form, of a list of equations between terms. */
  def equations(eqs: List[(Term, Term)]): Option[Substitution] = solve(eqs, Map.empty)

  @tailrec private def solve(eqs: List[(Term, Term)], solved: Substitution): Option[Substitution] = eqs match {
    case Nil                             => Some(solved)
    case (s, t) :: rest if s == t        => solve(rest, solved) // rule (b)
    case (t, v: Variable) :: rest if !isVariable(t) => solve((v, t) :: rest, solved) // rule (a)
    case (v: Variable, t) :: rest => // rule (d)
      if (Unify.occurCheck(v, t, Map.empty)) None
      else {
        val sigma: Substitution = Map(v -> t)
        solve(
          rest.map { case (a, b) => (Subst.term(sigma, a), Subst.term(sigma, b)) },
          solved.map { case (u, w) => u -> Subst.term(sigma, w) } + (v -> t)
        )
      }
    case (Function(f, xs), Function(g, ys)) :: rest => // rule (c)
      if (f == g && xs.size == ys.size) solve(xs.zip(ys) ++ rest, solved) else None
    case _ :: _ => None // a clash of constant or function symbols
  }

  private def isVariable(t: Term): Boolean = t match {
    case _: Variable => true
    case _           => false
  }
}
