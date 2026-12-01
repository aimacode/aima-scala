package aima.core.learning.knowledge

import scala.annotation.tailrec
import scala.math.Ordering.Double.TotalOrdering

/**
 * A term of a first-order literal of FOIL: a variable or a constant (there are no function symbols).
 *
 * @author Donato Meoli
 */
sealed trait Term extends Product with Serializable

final case class Variable(name: String) extends Term

final case class Constant(name: String) extends Term

/** An atomic sentence P(t<sub>1</sub>, ..., t<sub>n</sub>). */
final case class Literal(predicate: String, args: List[Term]) {

  /** The distinct variables of the literal, in the order of the arguments. */
  def variables: List[Variable] = args.collect { case v: Variable => v }.distinct

  def substitute(theta: Substitution): Literal =
    Literal(predicate, args.map {
      case v: Variable => theta.getOrElse(v, v)
      case c: Constant => c
    })
}

/** A Horn clause head &lArr; body, with the body as a conjunction of literals. */
final case class HornClause(head: Literal, body: List[Literal]) {

  /** The distinct variables of the clause, those of the head first. */
  def variables: List[Variable] = (head :: body).flatMap(_.variables).distinct
}

/**
  * <pre>
  * function FOIL(examples, target) returns a set of Horn clauses
  *   inputs: examples, set of examples
  *           target, a literal for the goal predicate
  *   local variables: clauses, set of clauses, initially empty
  *
  *   while examples contains positive examples do
  *     clause &larr; NEW-CLAUSE(examples, target)
  *     remove positive examples covered by clause from examples
  *     add clause to clauses
  *   return clauses
  *
  * function NEW-CLAUSE(examples, target) returns a Horn clause
  *   local variables: clause, a clause with target as head and an empty body
  *                    l, a literal to be added to the clause
  *                    extended_examples, a set of examples with values for new variables
  *
  *   extended_examples &larr; examples
  *   while extended_examples contains negative examples do
  *     l &larr; CHOOSE-LITERAL(NEW-LITERALS(clause), extended_examples)
  *     append l to the body of clause
  *     extended_examples &larr; set of examples created by applying EXTEND-EXAMPLE
  *       to each example in extended_examples
  *   return clause
  *
  * function EXTEND-EXAMPLE(example, literal) returns a set of examples
  *   if example satisfies literal
  *     then return the set of examples created by extending example with
  *       each possible constant value for each new variable in literal
  *   else return the empty set
  * </pre>
  *
  * Figure 19.12 (3rd edition; not in the 4th edition).
  *
  * The background knowledge is a set of ground facts, and an example is a substitution of constants for the
  * variables of the target (positive or negative); an extended example also binds the new variables of the body.
  * The positive examples covered by a clause are told to the knowledge base as facts of the target predicate, so
  * that the next clauses can use it, also recursively. NEW-LITERALS gives the literals of the predicates of the
  * knowledge base, in the order in which they first appear, whose arguments are variables of the clause or new
  * ones, at least one of them in the clause; CHOOSE-LITERAL takes the one of highest FOIL-gain (the first on
  * ties). A clause gives up after maxBodySize literals, or when no positive example is left, and FOIL stops when a
  * clause cannot exclude all the negative examples or covers no new positive one.
  */
final case class FOILKnowledgeBase(facts: List[Literal]) {
  import FOILKnowledgeBase._

  /** The predicates of the facts with their arities, in the order in which they first appear. */
  def predicates: List[(String, Int)] = facts.map(f => (f.predicate, f.args.size)).distinct

  def constants: List[Constant] = facts.flatMap(_.args.collect { case c: Constant => c }).distinct

  /** The knowledge base with a new ground fact. */
  def tell(fact: Literal): FOILKnowledgeBase = {
    require(fact.variables.isEmpty, s"not a ground fact: $fact")
    if (facts.contains(fact)) this else copy(facts = facts :+ fact)
  }

  /** The substitutions of constants for the variables of the query that make it one of the facts. */
  def ask(query: Literal): List[Substitution] = facts.flatMap(f => matchFact(query, f))

  /** The extensions of the example that satisfy the literal (none if it does not). */
  def extendExample(example: Substitution, literal: Literal): List[Substitution] =
    ask(literal.substitute(example)).map(example ++ _)

  def newLiterals(clause: HornClause): List[Literal] = {
    val shared = clause.variables
    predicates.flatMap {
      case (p, arity) =>
        val fresh                = Iterator.from(1).map(i => Variable("v" + i)).filterNot(shared.contains).take(arity - 1)
        val candidates: List[Term] = shared ++ fresh.toList
        tuples(candidates, arity)
          .filter(args => args.exists(t => shared.contains(t)))
          .map(args => Literal(p, args))
          .filterNot(clause.body.contains)
    }
  }

  /** The literal of highest FOIL-gain, the first one on ties. */
  def chooseLiteral(literals: List[Literal], positive: List[Substitution], negative: List[Substitution]): Literal =
    literals.maxBy(gain(_, positive, negative))

  /** FOIL-gain(l) = t (log<sub>2</sub>(p<sub>1</sub> / (p<sub>1</sub> + n<sub>1</sub>)) &minus;
    * log<sub>2</sub>(p<sub>0</sub> / (p<sub>0</sub> + n<sub>0</sub>))), where p<sub>0</sub> and n<sub>0</sub> are
    * the positive and negative examples before adding l to the clause, p<sub>1</sub> and n<sub>1</sub> their
    * extensions that satisfy l and t the positive examples that still have one; &minus;1 when there are no positive
    * examples or no extensions.
    */
  def gain(literal: Literal, positive: List[Substitution], negative: List[Substitution]): Double = {
    val postPositive = positive.flatMap(extendExample(_, literal))
    val postNegative = negative.flatMap(extendExample(_, literal))
    val post         = postPositive.size + postNegative.size
    if (positive.isEmpty || post == 0) -1.0
    else {
      val t   = positive.count(e => postPositive.exists(represents(_, e)))
      val pre = positive.size.toDouble / (positive.size + negative.size)
      t * (log2(postPositive.size.toDouble / post + 1e-12) - log2(pre))
    }
  }

  /** The clause learned by NEW-CLAUSE with the positive examples it covers, extended; None if it cannot exclude
    * all the negative examples.
    */
  def newClause(
      positive: List[Substitution],
      negative: List[Substitution],
      target: Literal,
      maxBodySize: Int = 8
  ): Option[(HornClause, List[Substitution])] = {
    @tailrec def loop(clause: HornClause, pos: List[Substitution], neg: List[Substitution])
        : Option[(HornClause, List[Substitution])] =
      if (neg.isEmpty) Some((clause, pos))
      else if (pos.isEmpty || clause.body.size >= maxBodySize) None
      else
        newLiterals(clause) match {
          case Nil => None
          case literals =>
            val l = chooseLiteral(literals, pos, neg)
            loop(clause.copy(body = clause.body :+ l), pos.flatMap(extendExample(_, l)), neg.flatMap(extendExample(_, l)))
        }
    loop(HornClause(target, Nil), positive, negative)
  }

  /** Tells the target facts of the examples covered by the extended examples, and returns the new knowledge base
    * with the examples left uncovered.
    */
  def updateExamples(target: Literal, examples: List[Substitution], extended: List[Substitution])
      : (FOILKnowledgeBase, List[Substitution]) = {
    val (covered, uncovered) = examples.partition(e => extended.exists(represents(_, e)))
    (covered.foldLeft(this)((kb, e) => kb.tell(target.substitute(e))), uncovered)
  }

  /** The clauses learned for the target, and the knowledge base with the target facts of the positive examples. */
  def foil(positive: List[Substitution], negative: List[Substitution], target: Literal)
      : (List[HornClause], FOILKnowledgeBase) = {
    @tailrec def loop(kb: FOILKnowledgeBase, pos: List[Substitution], clauses: List[HornClause])
        : (List[HornClause], FOILKnowledgeBase) =
      if (pos.isEmpty) (clauses, kb)
      else
        kb.newClause(pos, negative, target) match {
          case None => (clauses, kb)
          case Some((clause, extended)) =>
            val (next, uncovered) = kb.updateExamples(target, pos, extended)
            if (uncovered.size == pos.size) (clauses, next) else loop(next, uncovered, clauses :+ clause)
        }
    loop(this, positive, Nil)
  }
}

object FOILKnowledgeBase {

  /** The substitution that makes the query equal to the ground fact, if any. */
  def matchFact(query: Literal, fact: Literal): Option[Substitution] =
    if (query.predicate != fact.predicate || query.args.size != fact.args.size) None
    else
      query.args.zip(fact.args).foldLeft(Option(Map.empty[Variable, Constant])) {
        case (None, _) => None
        case (Some(theta), (v: Variable, c: Constant)) =>
          theta.get(v) match {
            case Some(bound) => if (bound == c) Some(theta) else None
            case None        => Some(theta.updated(v, c))
          }
        case (Some(theta), (q, f)) => if (q == f) Some(theta) else None
      }

  /** Whether the extended example d agrees with the example e on all its variables. */
  def represents(d: Substitution, e: Substitution): Boolean = e.forall { case (k, v) => d.get(k).contains(v) }

  /** The lists of n elements of xs, in lexicographic order. */
  def tuples(xs: List[Term], n: Int): List[List[Term]] =
    (1 to n).foldLeft(List(List.empty[Term]))((acc, _) =>
      for {
        t <- acc
        x <- xs
      } yield t :+ x
    )

  private def log2(x: Double): Double = math.log(x) / math.log(2.0)
}
