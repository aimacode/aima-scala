package aima.core.logic.fol

import aima.core.logic.fol.FOLResolution.FOLClause

/**
  * A sentence of first-order logic (section 8.2): an atomic sentence, or a complex sentence built with the
  * connectives and the quantifiers. As for propositional sentences, the operands of `==>` and `<=>` should be
  * parenthesized.
  *
  * @author Donato Meoli
  */
sealed trait FOLSentence {
  def unary_! : FOLSentence                  = FOLNot(this)
  def &(that: FOLSentence): FOLSentence      = FOLAnd(this, that)
  def |(that: FOLSentence): FOLSentence      = FOLOr(this, that)
  def ==>(that: FOLSentence): FOLSentence    = FOLImplies(this, that)
  def <=>(that: FOLSentence): FOLSentence    = FOLIff(this, that)
}

final case class AtomicSentence(atom: Predicate) extends FOLSentence {
  override def toString: String = atom.toString
}
final case class FOLNot(sentence: FOLSentence) extends FOLSentence {
  override def toString: String = s"~$sentence"
}
final case class FOLAnd(left: FOLSentence, right: FOLSentence) extends FOLSentence {
  override def toString: String = s"($left & $right)"
}
final case class FOLOr(left: FOLSentence, right: FOLSentence) extends FOLSentence {
  override def toString: String = s"($left | $right)"
}
final case class FOLImplies(premise: FOLSentence, conclusion: FOLSentence) extends FOLSentence {
  override def toString: String = s"($premise ==> $conclusion)"
}
final case class FOLIff(left: FOLSentence, right: FOLSentence) extends FOLSentence {
  override def toString: String = s"($left <=> $right)"
}
final case class ForAll(variable: Variable, sentence: FOLSentence) extends FOLSentence {
  override def toString: String = s"ForAll($variable, $sentence)"
}
final case class Exists(variable: Variable, sentence: FOLSentence) extends FOLSentence {
  override def toString: String = s"Exists($variable, $sentence)"
}

/**
  * The conversion of a first-order sentence into conjunctive normal form (section 9.5.1 of the 3rd and 4th
  * edition), as the CNFConverter of aima-java: (i) eliminate the implications and the biconditionals, (ii) move
  * the negations inwards, (iii) standardize the variables, so that each quantifier has a variable of its own, (iv)
  * skolemize, replacing each existential variable by a Skolem function of the universal variables in whose scope
  * it lies (a Skolem constant if there is none), (v) drop the universal quantifiers and (vi) distribute the
  * disjunctions over the conjunctions. The result is the list of clauses of FOLResolution.
  *
  * A variable keeps its name at its first quantifier, and is renamed with a numeric suffix at the others; the
  * Skolem functions and constants are SK1, SK2, ..., in the order in which the existential quantifiers are met.
  *
  * @author Donato Meoli
  */
object CNFConverter {

  def apply(s: FOLSentence): List[FOLClause] =
    distribute(dropUniversalQuantifiers(skolemize(standardizeVariables(moveNotInwards(eliminateImplications(s))))))

  /** The conjunction of the clauses of a list of sentences. */
  def apply(sentences: List[FOLSentence]): List[FOLClause] = sentences.flatMap(s => apply(s)).distinct

  /** Step (i): &alpha; &rArr; &beta; becomes &not;&alpha; &or; &beta;, and a biconditional the conjunction of two such. */
  def eliminateImplications(s: FOLSentence): FOLSentence = s match {
    case a: AtomicSentence => a
    case FOLNot(a)         => FOLNot(eliminateImplications(a))
    case FOLAnd(a, b)      => FOLAnd(eliminateImplications(a), eliminateImplications(b))
    case FOLOr(a, b)       => FOLOr(eliminateImplications(a), eliminateImplications(b))
    case FOLImplies(a, b)  => FOLOr(FOLNot(eliminateImplications(a)), eliminateImplications(b))
    case FOLIff(a, b) =>
      val (x, y) = (eliminateImplications(a), eliminateImplications(b))
      FOLAnd(FOLOr(FOLNot(x), y), FOLOr(FOLNot(y), x))
    case ForAll(v, a) => ForAll(v, eliminateImplications(a))
    case Exists(v, a) => Exists(v, eliminateImplications(a))
  }

  /** Step (ii): De Morgan's laws, the double negation, and &not;&forall;x p &equiv; &exist;x &not;p and its dual. */
  def moveNotInwards(s: FOLSentence): FOLSentence = s match {
    case a: AtomicSentence => a
    case FOLNot(a)         => negate(a)
    case FOLAnd(a, b)      => FOLAnd(moveNotInwards(a), moveNotInwards(b))
    case FOLOr(a, b)       => FOLOr(moveNotInwards(a), moveNotInwards(b))
    case ForAll(v, a)      => ForAll(v, moveNotInwards(a))
    case Exists(v, a)      => Exists(v, moveNotInwards(a))
    case other             => moveNotInwards(eliminateImplications(other))
  }

  /** The negation of a sentence, with the negations moved inwards. */
  private def negate(s: FOLSentence): FOLSentence = s match {
    case a: AtomicSentence => FOLNot(a)
    case FOLNot(a)         => moveNotInwards(a)
    case FOLAnd(a, b)      => FOLOr(negate(a), negate(b))
    case FOLOr(a, b)       => FOLAnd(negate(a), negate(b))
    case ForAll(v, a)      => Exists(v, negate(a))
    case Exists(v, a)      => ForAll(v, negate(a))
    case other             => negate(eliminateImplications(other))
  }

  /** The free variables of a sentence. */
  def freeVariables(s: FOLSentence): Set[Variable] = s match {
    case AtomicSentence(p) => p.variables.toSet
    case FOLNot(a)         => freeVariables(a)
    case FOLAnd(a, b)      => freeVariables(a) ++ freeVariables(b)
    case FOLOr(a, b)       => freeVariables(a) ++ freeVariables(b)
    case FOLImplies(a, b)  => freeVariables(a) ++ freeVariables(b)
    case FOLIff(a, b)      => freeVariables(a) ++ freeVariables(b)
    case ForAll(v, a)      => freeVariables(a) - v
    case Exists(v, a)      => freeVariables(a) - v
  }

  /** Step (iii): each quantifier gets a variable distinct from those of the other quantifiers and from the free ones. */
  def standardizeVariables(s: FOLSentence): FOLSentence =
    standardize(s, Map.empty, freeVariables(s).map(_.name))._1

  private def standardize(
      s: FOLSentence,
      renaming: Map[Variable, Variable],
      used: Set[String]
  ): (FOLSentence, Set[String]) = {
    def binary(a: FOLSentence, b: FOLSentence, make: (FOLSentence, FOLSentence) => FOLSentence) = {
      val (x, used1) = standardize(a, renaming, used)
      val (y, used2) = standardize(b, renaming, used1)
      (make(x, y), used2)
    }
    def quantified(v: Variable, a: FOLSentence, make: (Variable, FOLSentence) => FOLSentence) = {
      val name =
        if (!used.contains(v.name)) v.name
        else Iterator.from(1).map(k => s"${v.name}$k").find(n => !used.contains(n)).getOrElse(v.name)
      val w         = Variable(name)
      val (x, used1) = standardize(a, renaming.updated(v, w), used + name)
      (make(w, x), used1)
    }
    s match {
      case AtomicSentence(p) => (AtomicSentence(Predicate(p.name, p.args.map(rename(_, renaming)))), used)
      case FOLNot(a) =>
        val (x, used1) = standardize(a, renaming, used)
        (FOLNot(x), used1)
      case FOLAnd(a, b)     => binary(a, b, FOLAnd)
      case FOLOr(a, b)      => binary(a, b, FOLOr)
      case FOLImplies(a, b) => binary(a, b, FOLImplies)
      case FOLIff(a, b)     => binary(a, b, FOLIff)
      case ForAll(v, a)     => quantified(v, a, ForAll)
      case Exists(v, a)     => quantified(v, a, Exists)
    }
  }

  private def rename(t: Term, renaming: Map[Variable, Variable]): Term = t match {
    case v: Variable       => renaming.getOrElse(v, v)
    case c: Constant       => c
    case Function(f, args) => Function(f, args.map(rename(_, renaming)))
  }

  /**
    * Step (iv), on a sentence in negation normal form with standardized variables: each existential variable is
    * replaced by a Skolem term of the enclosing universal variables.
    */
  def skolemize(s: FOLSentence): FOLSentence = skolemize(s, Nil, 1)._1

  private def skolemize(s: FOLSentence, universals: List[Variable], next: Int): (FOLSentence, Int) = s match {
    case ForAll(v, a) =>
      val (x, n) = skolemize(a, universals :+ v, next)
      (ForAll(v, x), n)
    case Exists(v, a) =>
      val skolem: Term = if (universals.isEmpty) Constant(s"SK$next") else Function(s"SK$next", universals)
      skolemize(substitute(a, Map(v -> skolem)), universals, next + 1)
    case FOLAnd(a, b) =>
      val (x, n1) = skolemize(a, universals, next)
      val (y, n2) = skolemize(b, universals, n1)
      (FOLAnd(x, y), n2)
    case FOLOr(a, b) =>
      val (x, n1) = skolemize(a, universals, next)
      val (y, n2) = skolemize(b, universals, n1)
      (FOLOr(x, y), n2)
    case other => (other, next)
  }

  /** SUBST on a sentence: the bindings apply to the free occurrences of their variables. */
  def substitute(s: FOLSentence, theta: Substitution): FOLSentence = s match {
    case AtomicSentence(p) => AtomicSentence(Subst.atom(theta, p))
    case FOLNot(a)         => FOLNot(substitute(a, theta))
    case FOLAnd(a, b)      => FOLAnd(substitute(a, theta), substitute(b, theta))
    case FOLOr(a, b)       => FOLOr(substitute(a, theta), substitute(b, theta))
    case FOLImplies(a, b)  => FOLImplies(substitute(a, theta), substitute(b, theta))
    case FOLIff(a, b)      => FOLIff(substitute(a, theta), substitute(b, theta))
    case ForAll(v, a)      => ForAll(v, substitute(a, theta - v))
    case Exists(v, a)      => Exists(v, substitute(a, theta - v))
  }

  /** Step (v): the universal quantifiers are dropped, their variables being implicitly universal. */
  def dropUniversalQuantifiers(s: FOLSentence): FOLSentence = s match {
    case ForAll(_, a) => dropUniversalQuantifiers(a)
    case FOLAnd(a, b) => FOLAnd(dropUniversalQuantifiers(a), dropUniversalQuantifiers(b))
    case FOLOr(a, b)  => FOLOr(dropUniversalQuantifiers(a), dropUniversalQuantifiers(b))
    case other        => other
  }

  /**
    * Step (vi): the clauses of a quantifier-free sentence in negation normal form, distributing &or; over &and;;
    * the clauses are the lists of their distinct literals, without repeated clauses.
    */
  def distribute(s: FOLSentence): List[FOLClause] = s match {
    case AtomicSentence(p)         => List(List(FOLLiteral(p)))
    case FOLNot(AtomicSentence(p)) => List(List(FOLLiteral(p, positive = false)))
    case FOLAnd(a, b)              => (distribute(a) ++ distribute(b)).distinct
    case FOLOr(a, b) =>
      (for {
        x <- distribute(a)
        y <- distribute(b)
      } yield FOLResolution.makeClause(x ++ y)).distinct
    case other => throw new IllegalArgumentException(s"not a quantifier-free sentence in negation normal form: $other")
  }
}
