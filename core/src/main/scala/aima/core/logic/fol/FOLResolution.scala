package aima.core.logic.fol

import scala.annotation.tailrec

/**
  * A literal of first-order logic: an atomic sentence or its negation.
  *
  * @author Donato Meoli
  */
final case class FOLLiteral(atom: Predicate, positive: Boolean = true) {
  def negated: FOLLiteral = copy(positive = !positive)

  def substitute(theta: Substitution): FOLLiteral = copy(atom = Subst.atom(theta, atom))

  override def toString: String = if (positive) atom.toString else s"~$atom"
}

/**
  * Resolution for first-order logic (section 9.5 of the 3rd and 4th edition), as in aima-python's logic.py
  * (fol_resolution, with demodulate and paramodulate): the clauses are in conjunctive normal form (section 9.5.1),
  * i.e., disjunctions of literals whose variables are universally quantified, and a clause is the list of its
  * distinct literals (the empty list is the empty clause). Equality is the predicate Equal of arity 2.
  *
  * The query, a conjunction of atomic sentences whose variables are read existentially, is proved by refutation: the
  * clause of its negated conjuncts is added and the clauses are resolved until the empty clause appears. The
  * strategy is the set of support of section 9.5.6, with the unit preference: each step takes the shortest clause
  * derived from the negated query (the given clause), resolves it with the usable clauses and with itself, and
  * factors the resolvents; the clauses equal to one already seen, up to the order of their literals and the names of
  * their variables, are dropped, as are the tautologies. With equality, the steps also paramodulate the given clause
  * with the usable ones, both ways, and resolve a literal &not;Equal(s, t) with s and t unifiable (section 9.5.5).
  * The search stops with false when the set of support is exhausted, or more than maxClauses clauses have been seen.
  *
  * The variables of a clause are standardized apart before each inference, with a suffix that is distinct for every
  * inference.
  *
  * @author Donato Meoli
  */
object FOLResolution {

  type FOLClause = List[FOLLiteral]

  def apply(clauses: List[FOLClause], query: List[Predicate]): Boolean =
    apply(clauses, query, equality = false, maxClauses = 5000)

  def apply(clauses: List[FOLClause], query: List[Predicate], equality: Boolean, maxClauses: Int): Boolean = {
    val usable  = clauses.filterNot(isTautology)
    val negated = makeClause(query.map(p => FOLLiteral(p, positive = false)))

    @tailrec def loop(support: List[FOLClause], usable: List[FOLClause], seen: Set[String], step: Int): Boolean =
      support.sortBy(_.size) match {
        case Nil => false
        case given :: others =>
          val resolved = (usable :+ given).zipWithIndex.flatMap {
            case (other, k) =>
              val id = s"$step.$k"
              resolvents(given, other, id) ++
                (if (equality) paramodulate(given, other, s"$id.p") ++ paramodulate(other, given, s"$id.q") else Nil)
          }
          val reflexive =
            if (!equality) Nil
            else
              given.collect {
                case lit @ FOLLiteral(Predicate("Equal", List(s, t)), false) =>
                  Unify.terms(s, t, Some(Map.empty)).map(theta => substitute(given.filterNot(_ == lit), theta))
              }.flatten
          val derived = resolved ++ reflexive
          if (derived.exists(_.isEmpty)) true
          else {
            val (newSupport, newSeen) = derived.flatMap(c => c :: factors(c)).foldLeft((others, seen)) {
              case ((sup, sn), d) =>
                val key = canonical(d)
                if (sn.contains(key) || isTautology(d)) (sup, sn) else (sup :+ d, sn + key)
            }
            if (newSeen.size > maxClauses) false else loop(newSupport, usable :+ given, newSeen, step + 1)
          }
      }

    loop(List(negated), usable, usable.map(canonical).toSet + canonical(negated), 0)
  }

  /** The clause of the given literals, without repetitions, in the order of their first occurrence. */
  def makeClause(literals: List[FOLLiteral]): FOLClause = literals.distinct

  def isTautology(clause: FOLClause): Boolean = clause.exists(l => clause.contains(l.negated))

  def substitute(clause: FOLClause, theta: Substitution): FOLClause = makeClause(clause.map(_.substitute(theta)))

  /** The variables of a clause, in order of first occurrence. */
  def variables(clause: FOLClause): List[Variable] = clause.flatMap(_.atom.variables).distinct

  /** STANDARDIZE-VARIABLES: the clause with its variables renamed apart by the suffix. */
  def standardize(clause: FOLClause, suffix: String): FOLClause = {
    val renaming: Substitution =
      variables(clause).map(v => v -> Variable(s"${v.name.takeWhile(_ != '#')}#$suffix")).toMap
    clause.map(_.substitute(renaming))
  }

  /** A string equal for the clauses equal up to the order of their literals and the names of their variables. */
  def canonical(clause: FOLClause): String = {
    val sorted   = clause.sortBy(_.toString)
    val renaming = variables(sorted).zipWithIndex.map { case (v, i) => v -> (Variable(s"#$i"): Term) }.toMap
    sorted.map(_.substitute(renaming).toString).sorted.mkString(" | ")
  }

  /** The binary resolvents of two clauses, after renaming the variables of cj apart from those of ci by the suffix. */
  def resolvents(ci: FOLClause, cj: FOLClause, suffix: String): List[FOLClause] = {
    val renamed = standardize(cj, suffix)
    for {
      li    <- ci
      lj    <- renamed if li.positive != lj.positive
      theta <- Unify.atoms(li.atom, lj.atom, Some(Map.empty)).toList
    } yield substitute(ci.filterNot(_ == li) ++ renamed.filterNot(_ == lj), theta)
  }

  /** The factors of a clause: two literals of the same sign that unify become one. */
  def factors(clause: FOLClause): List[FOLClause] =
    for {
      (li, i) <- clause.zipWithIndex
      lj      <- clause.drop(i + 1) if li.positive == lj.positive
      theta   <- Unify.atoms(li.atom, lj.atom, Some(Map.empty)).toList
    } yield substitute(clause, theta)

  /** The paths (lists of argument indices) and the subterms, constants or compound, of the arguments of a term list. */
  def subterms(args: List[Term]): List[(List[Int], Term)] =
    args.zipWithIndex.flatMap[(List[Int], Term)] {
      case (_: Variable, _) => Nil
      case (c: Constant, k) => List((List(k), c))
      case (f @ Function(_, fargs), k) =>
        (List(k), f) :: subterms(fargs).map { case (path, t) => (k :: path, t) }
    }

  /** The term list with the term at the path replaced by the new one. */
  def replaceAt(args: List[Term], path: List[Int], term: Term): List[Term] = path match {
    case Nil => args
    case k :: rest =>
      args.zipWithIndex.map {
        case (arg, i) if i == k =>
          (rest, arg) match {
            case (Nil, _)                    => term
            case (_, Function(name, fargs)) => Function(name, replaceAt(fargs, rest, term))
            case _                           => arg
          }
        case (arg, _) => arg
      }
  }

  private def replaceAt(p: Predicate, path: List[Int], term: Term): Predicate =
    p.copy(args = replaceAt(p.args, path, term))

  /** One-way unification: a substitution for the variables of the pattern only that makes it equal to the term. */
  def matchTerm(pattern: Term, term: Term, theta: Substitution): Option[Substitution] = (pattern, term) match {
    case (v: Variable, _) =>
      theta.get(v) match {
        case Some(bound) => if (bound == term) Some(theta) else None
        case None        => Some(theta + (v -> term))
      }
    case (Function(f, ps), Function(g, ts)) if f == g && ps.size == ts.size =>
      ps.zip(ts).foldLeft(Option(theta)) { case (acc, (p, t)) => acc.flatMap(matchTerm(p, t, _)) }
    case _ => if (pattern == term) Some(theta) else None
  }

  /**
    * Demodulation (section 9.5.5): every subterm of the clause that is an instance of the left side x of the unit
    * equation Equal(x, z) is rewritten with the matching instance of z, until none is left.
    */
  def demodulate(equation: Predicate, clause: FOLClause): FOLClause = equation.args match {
    case List(x, z) =>
      def rewrite(lit: FOLLiteral): Option[FOLLiteral] =
        subterms(lit.atom.args).iterator
          .flatMap { case (path, t) => matchTerm(x, t, Map.empty).map(theta => (path, theta)) }
          .nextOption()
          .map { case (path, theta) => lit.copy(atom = replaceAt(lit.atom, path, Subst.term(theta, z))) }

      @tailrec def loop(c: FOLClause): FOLClause = {
        val rewritten = c.map(lit => rewrite(lit))
        if (rewritten.forall(_.isEmpty)) c
        else loop(makeClause(c.zip(rewritten).map { case (lit, r) => r.getOrElse(lit) }))
      }

      loop(clause)
    case _ => clause
  }

  /**
    * Paramodulation (section 9.5.5): for every literal Equal(x, z) of c1 and every subterm of c2 that unifies with x,
    * the clause of the other literals of c1 and of c2 with that subterm replaced by z, under the unifier; equality
    * being symmetric, Equal(x, z) also replaces the subterms that unify with z by x. The variables of c2 are renamed
    * apart by the suffix.
    */
  def paramodulate(c1: FOLClause, c2: FOLClause, suffix: String): List[FOLClause] = {
    val renamed = standardize(c2, suffix)
    for {
      equation <- c1
      if equation.positive && equation.atom.name == "Equal" && equation.atom.args.size == 2
      others = c1.filterNot(_ == equation)
      (x, z) <- List(
        (equation.atom.args(0), equation.atom.args(1)),
        (equation.atom.args(1), equation.atom.args(0))
      )
      lit       <- renamed
      (path, t) <- subterms(lit.atom.args)
      theta     <- Unify.terms(x, t, Some(Map.empty)).toList
    } yield {
      val replaced = lit.copy(atom = replaceAt(lit.atom, path, z))
      substitute(others ++ renamed.map(l => if (l == lit) replaced else l), theta)
    }
  }
}
