package aima.core.learning

import aima.core.learning.DataSet.Example

import scala.annotation.tailrec

/** A decision list: a sequence of tests, each a conjunction of attribute = value literals with an outcome; an
  * example takes the outcome of the first test it satisfies, or the default if it satisfies none.
  *
  * @author Donato Meoli
  */
final case class DecisionList(rules: List[(Map[String, String], String)], default: String) {
  def classify(example: Example): String =
    rules.collectFirst { case (test, outcome) if DecisionList.satisfies(example, test) => outcome }.getOrElse(default)
}

object DecisionList {
  def satisfies(example: Example, test: Map[String, String]): Boolean =
    test.forall { case (attribute, value) => example.get(attribute).contains(value) }
}

/**
  * <pre>
  * function DECISION-LIST-LEARNING(examples) returns a decision list, or failure
  *
  *   if examples is empty then return the trivial decision list No
  *   t &larr; a test that matches a nonempty subset examples<sub>t</sub> of examples
  *       such that the members of examples<sub>t</sub> are all positive or all negative
  *   if there is no such t then return failure
  *   if the examples in examples<sub>t</sub> are positive then o &larr; Yes else o &larr; No
  *   return a decision list with initial test t and outcome o and remaining tests given by
  *       DECISION-LIST-LEARNING(examples &minus; examples<sub>t</sub>)
  * </pre>
  *
  * Figure 18.11 (3rd edition; 19.11 in the 4th edition).
  *
  * The tests are the conjunctions of at most maxLiterals literals (the k of k-DL), tried from the shortest, the
  * attributes in the order of the data set and the values in the order of the examples; only tests that match some
  * example are tried. The outcome is the target value the matched examples share, so the target need not be
  * boolean, and the trivial decision list gives the default value.
  */
object DecisionListLearning {

  def apply(dataSet: DataSet, maxLiterals: Int, default: String = "No"): Option[DecisionList] = {
    def tests(examples: List[Example]): Iterator[Map[String, String]] =
      (1 to maxLiterals).iterator.flatMap { n =>
        dataSet.attributes.combinations(n).flatMap { attributes =>
          examples.map(e => attributes.flatMap(a => e.get(a).map(a -> _)).toMap).distinct.filter(_.size == n)
        }
      }

    def pure(test: Map[String, String], examples: List[Example]): Option[String] =
      examples.filter(DecisionList.satisfies(_, test)).map(_.get(dataSet.target)) match {
        case Some(outcome) :: rest if rest.forall(_.contains(outcome)) => Some(outcome)
        case _                                                         => None
      }

    @tailrec def learn(examples: List[Example], rules: List[(Map[String, String], String)]): Option[DecisionList] =
      if (examples.isEmpty) Some(DecisionList(rules.reverse, default))
      else
        tests(examples).map(t => (t, pure(t, examples))).collectFirst { case (t, Some(o)) => (t, o) } match {
          case None => None
          case Some((t, o)) =>
            learn(examples.filterNot(DecisionList.satisfies(_, t)), (t, o) :: rules)
        }

    learn(dataSet.examples, Nil)
  }
}
