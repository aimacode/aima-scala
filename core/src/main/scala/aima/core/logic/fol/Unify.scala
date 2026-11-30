package aima.core.logic.fol

import scala.annotation.tailrec

/**
  * <pre>
  * function UNIFY(x, y, &theta;=empty) returns a substitution to make x and y identical, or failure
  *   if &theta; = failure then return failure
  *   else if x = y then return &theta;
  *   else if VARIABLE?(x) then return UNIFY-VAR(x, y, &theta;)
  *   else if VARIABLE?(y) then return UNIFY-VAR(y, x, &theta;)
  *   else if COMPOUND?(x) and COMPOUND?(y) then
  *     return UNIFY(ARGS(x), ARGS(y), UNIFY(OP(x), OP(y), &theta;))
  *   else if LIST?(x) and LIST?(y) then
  *     return UNIFY(REST(x), REST(y), UNIFY(FIRST(x), FIRST(y), &theta;))
  *   else return failure
  *
  * function UNIFY-VAR(var, x, &theta;) returns a substitution
  *   if {var/val} &isin; &theta; for some val then return UNIFY(val, x, &theta;)
  *   else if {x/val} &isin; &theta; for some val then return UNIFY(var, val, &theta;)
  *   else if OCCUR-CHECK?(var, x) then return failure
  *   else return add {var/x} to &theta;
  * </pre>
  *
  * Figure 9.1 (3rd and 4th edition): the unification algorithm. Failure is None; the compound expressions are the
  * function terms and the atomic sentences, whose OP is their symbol and whose ARGS are their argument lists.
  *
  * @author Donato Meoli
  */
object Unify {

  def apply(x: Predicate, y: Predicate): Option[Substitution] = atoms(x, y, Some(Map.empty))

  def atoms(x: Predicate, y: Predicate, theta: Option[Substitution]): Option[Substitution] =
    if (theta.isEmpty) None
    else if (x == y) theta
    else if (x.name == y.name) lists(x.args, y.args, theta)
    else None

  def terms(x: Term, y: Term, theta: Option[Substitution]): Option[Substitution] = theta match {
    case None => None
    case Some(th) =>
      (x, y) match {
        case _ if x == y                        => theta
        case (v: Variable, _)                   => unifyVar(v, y, th)
        case (_, v: Variable)                   => unifyVar(v, x, th)
        case (Function(f, xs), Function(g, ys)) => if (f == g) lists(xs, ys, theta) else None
        case _                                  => None
      }
  }

  @tailrec def lists(xs: List[Term], ys: List[Term], theta: Option[Substitution]): Option[Substitution] =
    (xs, ys) match {
      case (Nil, Nil)           => theta
      case (x :: xr, y :: yr)   => lists(xr, yr, terms(x, y, theta))
      case _                    => None
    }

  private def unifyVar(v: Variable, x: Term, theta: Substitution): Option[Substitution] =
    theta.get(v) match {
      case Some(value) => terms(value, x, Some(theta))
      case None =>
        x match {
          case xv: Variable if theta.contains(xv) => terms(v, theta(xv), Some(theta))
          case _                                  => if (occurCheck(v, x, theta)) None else Some(theta + (v -> x))
        }
    }

  /** OCCUR-CHECK?: true if the variable occurs in the term, once the bindings of &theta; are applied. */
  def occurCheck(v: Variable, x: Term, theta: Substitution): Boolean = x match {
    case xv: Variable      => xv == v || theta.get(xv).exists(occurCheck(v, _, theta))
    case _: Constant       => false
    case Function(_, args) => args.exists(occurCheck(v, _, theta))
  }
}
