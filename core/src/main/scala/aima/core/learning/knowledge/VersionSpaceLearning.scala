package aima.core.learning.knowledge

/**
  * <pre>
  * function VERSION-SPACE-LEARNING(examples) returns a version space
  *   local variables: V, the version space: the set of all hypotheses
  *
  *   V &larr; the set of all hypotheses
  *   for each example e in examples do
  *     if V is not empty then V &larr; VERSION-SPACE-UPDATE(V, e)
  *   return V
  *
  * function VERSION-SPACE-UPDATE(V, e) returns an updated version space
  *
  *   V &larr; {h &isin; V : h is consistent with e}
  * </pre>
  *
  * Figure 19.3 (3rd edition; not in the 4th edition).
  *
  * The version space is enumerated explicitly rather than by its boundary sets: the hypotheses are the disjunctions
  * of conjunctions of tests, each test being that an attribute equals a value it takes in a positive example or
  * differs from a value it takes in a negative example. Their number is doubly exponential in the number of
  * attributes, so this is for very small examples only.
  *
  * @author Donato Meoli
  */
object VersionSpaceLearning {
  import Hypotheses._

  def apply(examples: List[GoalExample]): List[Hypothesis] =
    examples.foldLeft(allHypotheses(examples))((v, e) => if (v.isEmpty) v else versionSpaceUpdate(v, e))

  def versionSpaceUpdate(v: List[Hypothesis], e: GoalExample): List[Hypothesis] = v.filter(isConsistent(e, _))

  /** For each attribute, the tests on it: Is(v) for its values in positive examples, IsNot(v) in negative ones. */
  def valuesTable(examples: List[GoalExample]): List[(String, List[ValueTest])] =
    examples.flatMap(_.attributes.keys).distinct.map { a =>
      val tests = examples.flatMap { e =>
        e.attributes.get(a).map(v => (if (e.goal) Is(v) else IsNot(v)): ValueTest)
      }
      (a, tests.distinct)
    }

  /** All the hypotheses: the nonempty disjunctions of the conjunctions of one test for each of some attributes. */
  def allHypotheses(examples: List[GoalExample]): List[Hypothesis] = {
    val conjunctions: List[Conjunction] = nonEmptySubsets(valuesTable(examples)).flatMap { columns =>
      columns.foldRight(List(Map.empty[String, ValueTest])) {
        case ((a, tests), rest) =>
          for {
            t <- tests
            r <- rest
          } yield r.updated(a, t)
      }
    }
    nonEmptySubsets(conjunctions)
  }
}
