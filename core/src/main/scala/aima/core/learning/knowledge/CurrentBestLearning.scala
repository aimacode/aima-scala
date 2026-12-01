package aima.core.learning.knowledge

import scala.util.Random

/**
  * <pre>
  * function CURRENT-BEST-LEARNING(examples, h) returns a hypothesis or fail
  *
  *   if examples is empty then
  *     return h
  *   e &larr; FIRST(examples)
  *   if e is consistent with h then
  *     return CURRENT-BEST-LEARNING(REST(examples), h)
  *   else if e is a false positive for h then
  *     for each h&prime; in specializations of h consistent with examples seen so far do
  *       h&Prime; &larr; CURRENT-BEST-LEARNING(REST(examples), h&prime;)
  *       if h&Prime; &ne; fail then return h&Prime;
  *   else if e is a false negative for h then
  *     for each h&prime; in generalizations of h consistent with examples seen so far do
  *       h&Prime; &larr; CURRENT-BEST-LEARNING(REST(examples), h&prime;)
  *       if h&Prime; &ne; fail then return h&Prime;
  *   return fail
  * </pre>
  *
  * Figure 19.2 (3rd edition; not in the 4th edition).
  *
  * The result is None for fail. The hypothesis is a disjunction of conjunctions of attribute tests. A specialization
  * adds to one conjunction a test that the attribute differs from its value in one of the examples seen so far, or
  * drops some of the conjunctions; a generalization drops some tests of one conjunction, or adds a conjunction of
  * some of the attribute values of the false negative. The candidates are tried in random order, as the book leaves
  * the choice among them open.
  *
  * @author Donato Meoli
  */
object CurrentBestLearning {
  import Hypotheses._

  def apply(examples: List[GoalExample], h: Hypothesis, random: Random): Option[Hypothesis] =
    learn(examples, h, Nil, random)

  private def learn(examples: List[GoalExample], h: Hypothesis, seen: List[GoalExample], random: Random)
      : Option[Hypothesis] =
    examples match {
      case Nil => Some(h)
      case e :: rest =>
        val soFar = seen :+ e
        if (isConsistent(e, h)) learn(rest, h, soFar, random)
        else {
          val candidates =
            if (falsePositive(e, h)) specializations(soFar, h, random) else generalizations(soFar, h, random)
          candidates.iterator.map(learn(rest, _, soFar, random)).collectFirst { case Some(found) => found }
        }
    }

  /** The specializations of h consistent with the examples, in random order. */
  def specializations(examples: List[GoalExample], h: Hypothesis, random: Random): List[Hypothesis] = {
    val added = for {
      (d, i) <- h.zipWithIndex
      e      <- examples
      (a, v) <- e.attributes.toList
      if !d.contains(a)
    } yield h.updated(i, d.updated(a, IsNot(v): ValueTest))
    val dropped = nonEmptySubsets(h.indices.toList).map { drop =>
      h.zipWithIndex.collect { case (d, i) if !drop.contains(i) => d }
    }
    random.shuffle((added ++ dropped).distinct.filter(consistentWithAll(examples, _)))
  }

  /** The generalizations of h consistent with the examples, the last of which is the false negative, in random
    * order.
    */
  def generalizations(examples: List[GoalExample], h: Hypothesis, random: Random): List[Hypothesis] = {
    val removed = for {
      (d, i)     <- h.zipWithIndex
      attributes <- nonEmptySubsets(d.keys.toList)
    } yield h.updated(i, d -- attributes)
    val e = examples.last
    val ors = nonEmptySubsets(e.attributes.keys.toList).map { attributes =>
      h :+ attributes.map(a => (a, Is(e.attributes(a)): ValueTest)).toMap
    }
    random.shuffle((removed ++ ors).distinct.filter(consistentWithAll(examples, _)))
  }
}
