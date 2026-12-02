package aima.core.logic.propositional

/**
  * A sentence of propositional logic (section 7.4.1): a proposition symbol, one of the constants True and False, or a
  * complex sentence built with the connectives not, and, or, implies and iff.
  *
  * The operators below build sentences, but Scala gives `==>` and `<=>` a higher precedence than `&` and `|`, so
  * the operands of a complex sentence should be parenthesized.
  *
  * @author Donato Meoli
  */
sealed trait Sentence {
  def unary_! : Sentence                 = Not(this)
  def &(that: Sentence): Sentence        = And(this, that)
  def |(that: Sentence): Sentence        = Or(this, that)
  def ==>(that: Sentence): Sentence      = Implies(this, that)
  def <=>(that: Sentence): Sentence      = Iff(this, that)
  def symbols: List[Symbol]              = Sentence.symbols(this)
  def isTrueIn(model: Model): Option[Boolean] = Sentence.plTrue(this, model)
}

final case class Symbol(name: String) extends Sentence {
  override def toString: String = name
}
/** The constant True of the grammar of figure 7.7, an atomic sentence true in every model. */
case object True extends Sentence {
  override def toString: String = "True"
}
/** The constant False of the grammar of figure 7.7, an atomic sentence false in every model. */
case object False extends Sentence {
  override def toString: String = "False"
}
final case class Not(sentence: Sentence) extends Sentence {
  override def toString: String = s"~$sentence"
}
final case class And(left: Sentence, right: Sentence) extends Sentence {
  override def toString: String = s"($left & $right)"
}
final case class Or(left: Sentence, right: Sentence) extends Sentence {
  override def toString: String = s"($left | $right)"
}
final case class Implies(premise: Sentence, conclusion: Sentence) extends Sentence {
  override def toString: String = s"($premise ==> $conclusion)"
}
final case class Iff(left: Sentence, right: Sentence) extends Sentence {
  override def toString: String = s"($left <=> $right)"
}

object Sentence {

  /** The proposition symbols of a sentence, without repetitions, in order of first occurrence. */
  def symbols(s: Sentence): List[Symbol] = occurrences(s).distinct

  private def occurrences(s: Sentence): List[Symbol] = s match {
    case p: Symbol        => List(p)
    case True | False     => Nil
    case Not(a)           => occurrences(a)
    case And(a, b)        => occurrences(a) ++ occurrences(b)
    case Or(a, b)         => occurrences(a) ++ occurrences(b)
    case Implies(a, b)    => occurrences(a) ++ occurrences(b)
    case Iff(a, b)        => occurrences(a) ++ occurrences(b)
  }

  /** The conjunction of a non-empty list of sentences. */
  def conjunction(sentences: List[Sentence]): Sentence = sentences.reduceLeft[Sentence](And(_, _))

  /** The disjunction of a non-empty list of sentences. */
  def disjunction(sentences: List[Sentence]): Sentence = sentences.reduceLeft[Sentence](Or(_, _))

  /**
    * PL-TRUE?: the truth value of a sentence in a model. The model may be partial, so the value is None when the
    * assigned symbols do not determine it (e.g., P | Q is true as soon as P is, whatever the value of Q).
    */
  def plTrue(s: Sentence, model: Model): Option[Boolean] = s match {
    case p: Symbol => model.get(p)
    case True      => Some(true)
    case False     => Some(false)
    case Not(a)    => plTrue(a, model).map(!_)
    case And(a, b) =>
      (plTrue(a, model), plTrue(b, model)) match {
        case (Some(false), _) | (_, Some(false)) => Some(false)
        case (Some(true), Some(true))            => Some(true)
        case _                                   => None
      }
    case Or(a, b) =>
      (plTrue(a, model), plTrue(b, model)) match {
        case (Some(true), _) | (_, Some(true)) => Some(true)
        case (Some(false), Some(false))        => Some(false)
        case _                                 => None
      }
    case Implies(a, b) => plTrue(Or(Not(a), b), model)
    case Iff(a, b) =>
      for {
        x <- plTrue(a, model)
        y <- plTrue(b, model)
      } yield x == y
  }
}

/**
  * A literal: a proposition symbol (positive literal) or its negation (negative literal).
  */
final case class Literal(symbol: Symbol, positive: Boolean = true) {
  def negated: Literal = copy(positive = !positive)

  /** The value of the literal in a (possibly partial) model, None when its symbol is unassigned. */
  def value(model: Model): Option[Boolean] = model.get(symbol).map(_ == positive)

  override def toString: String = if (positive) symbol.name else s"~${symbol.name}"
}

/**
  * The conversion of a sentence into conjunctive normal form (section 7.5.2): biconditionals and implications are
  * eliminated, negations are moved inwards and disjunctions are distributed over conjunctions, all in one pass that
  * carries the polarity of each subsentence; the result is a set of clauses. True gives no clause and False the
  * empty clause, so that True absorbs a disjunction and False a conjunction, and no constant is left as a symbol.
  */
object CNF {

  def apply(s: Sentence): Set[Clause] = cnf(s, positive = true)

  def apply(sentences: List[Sentence]): Set[Clause] = sentences.flatMap(cnf(_, positive = true)).toSet

  /** True for a clause that contains a literal and its negation, so it holds in every model. */
  def isTautology(c: Clause): Boolean = c.exists(l => c.contains(l.negated))

  /** The proposition symbols of a set of clauses, without repetitions. */
  def symbols(clauses: Set[Clause]): List[Symbol] = clauses.toList.flatMap(_.toList.map(_.symbol)).distinct

  private def cnf(s: Sentence, positive: Boolean): Set[Clause] = s match {
    case p: Symbol     => Set(Set(Literal(p, positive)))
    case True          => if (positive) Set.empty[Clause] else Set(Set.empty[Literal])
    case False         => if (positive) Set(Set.empty[Literal]) else Set.empty[Clause]
    case Not(a)        => cnf(a, !positive)
    case And(a, b)     => if (positive) cnf(a, positive) ++ cnf(b, positive) else disjoin(cnf(a, positive), cnf(b, positive))
    case Or(a, b)      => if (positive) disjoin(cnf(a, positive), cnf(b, positive)) else cnf(a, positive) ++ cnf(b, positive)
    case Implies(a, b) => cnf(Or(Not(a), b), positive)
    case Iff(a, b)     => cnf(And(Implies(a, b), Implies(b, a)), positive)
  }

  private def disjoin(xs: Set[Clause], ys: Set[Clause]): Set[Clause] =
    for {
      x <- xs
      y <- ys
    } yield x ++ y
}
