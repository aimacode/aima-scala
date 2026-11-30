package aima.core.logic.fol

/**
  * A term of first-order logic (section 8.2.4): a variable, a constant symbol, or a function symbol applied to a
  * list of terms.
  *
  * @author Donato Meoli
  */
sealed trait Term {
  def variables: List[Variable] = this match {
    case v: Variable          => List(v)
    case _: Constant          => Nil
    case Function(_, args)    => args.flatMap(_.variables).distinct
  }
}

final case class Variable(name: String) extends Term {
  override def toString: String = name
}

final case class Constant(name: String) extends Term {
  override def toString: String = name
}

final case class Function(name: String, args: List[Term]) extends Term {
  override def toString: String = s"$name(${args.mkString(", ")})"
}

/**
  * An atomic sentence: a predicate symbol applied to a list of terms.
  */
final case class Predicate(name: String, args: List[Term]) {
  def variables: List[Variable] = args.flatMap(_.variables).distinct

  override def toString: String = if (args.isEmpty) name else s"$name(${args.mkString(", ")})"
}

/**
  * A first-order definite clause: a conjunction of atomic sentences (the premises) implying an atomic sentence
  * (the conclusion); a fact has no premises. Its variables are implicitly universally quantified.
  */
final case class DefiniteClause(premises: List[Predicate], conclusion: Predicate) {
  def variables: List[Variable] = (premises.flatMap(_.variables) ++ conclusion.variables).distinct

  /** STANDARDIZE-VARIABLES: the clause with each variable renamed apart by the given suffix. */
  def standardize(suffix: String): DefiniteClause = {
    val renaming: Substitution = variables.map(v => v -> Variable(s"${v.name}#$suffix")).toMap
    DefiniteClause(premises.map(Subst.atom(renaming, _)), Subst.atom(renaming, conclusion))
  }

  override def toString: String =
    if (premises.isEmpty) conclusion.toString else s"${premises.mkString(" & ")} ==> $conclusion"
}

object DefiniteClause {
  def fact(p: Predicate): DefiniteClause = DefiniteClause(Nil, p)
}

/**
  * SUBST(&theta;, x): the result of applying the substitution &theta; to a term or an atomic sentence. A binding may
  * refer to variables bound elsewhere in &theta; (UNIFY builds such triangular substitutions), so the bindings are
  * followed until a term without bound variables is reached.
  */
object Subst {

  def term(theta: Substitution, t: Term): Term = t match {
    case v: Variable       => theta.get(v).fold[Term](v)(term(theta, _))
    case c: Constant       => c
    case Function(f, args) => Function(f, args.map(term(theta, _)))
  }

  def atom(theta: Substitution, p: Predicate): Predicate = Predicate(p.name, p.args.map(term(theta, _)))
}
