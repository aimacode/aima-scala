package aima.core.learning

import aima.core.learning.DataSet.Example

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/** A decision tree: a leaf gives the classification, a fork tests an attribute and follows the branch labeled with
  * its value; a value with no branch takes the default, the plurality value of the examples at the fork.
  *
  * @author Donato Meoli
  */
sealed trait DecisionTree {
  def classify(example: Example): String
}

final case class DecisionLeaf(value: String) extends DecisionTree {
  def classify(example: Example): String = value
}

final case class DecisionFork(attribute: String, branches: Map[String, DecisionTree], default: String)
    extends DecisionTree {
  def classify(example: Example): String =
    example.get(attribute).flatMap(branches.get).fold(default)(_.classify(example))
}

/**
  * <pre>
  * function LEARN-DECISION-TREE(examples, attributes, parent_examples) returns a tree
  *
  *   if examples is empty then return PLURALITY-VALUE(parent_examples)
  *   else if all examples have the same classification then return the classification
  *   else if attributes is empty then return PLURALITY-VALUE(examples)
  *   else
  *     A &larr; argmax<sub>a &isin; attributes</sub> IMPORTANCE(a, examples)
  *     tree &larr; a new decision tree with root test A
  *     for each value v of A do
  *       exs &larr; {e : e &isin; examples and e.A = v}
  *       subtree &larr; LEARN-DECISION-TREE(exs, attributes &minus; A, examples)
  *       add a branch to tree with label (A = v) and subtree subtree
  *     return tree
  * </pre>
  *
  * Figure 18.5 (3rd edition, as DECISION-TREE-LEARNING; 19.5 in the 4th edition).
  *
  * IMPORTANCE is the information gain of section 19.3.3 (18.3.4 in the 3rd edition); ties between attributes go to
  * the first one in the order of the data set, and PLURALITY-VALUE breaks its ties at random. The values of an
  * attribute are all those it takes in the data set, so a value missing from the examples at a fork gets a leaf
  * with the plurality value of those examples. The optional maximum depth (the number of tests on a path) gives
  * the learner of increasing complexity used by [[ModelSelection]].
  */
object DecisionTreeLearning {

  def apply(dataSet: DataSet, random: Random, maxDepth: Int = Int.MaxValue): DecisionTree = {
    val target = dataSet.target

    def learn(examples: List[Example], attributes: List[String], parentExamples: List[Example], depth: Int)
        : DecisionTree =
      if (examples.isEmpty) DecisionLeaf(pluralityValue(parentExamples, dataSet, random))
      else if (examples.forall(_.get(target) == examples.head.get(target)))
        DecisionLeaf(examples.head.getOrElse(target, pluralityValue(examples, dataSet, random)))
      else if (attributes.isEmpty || depth >= maxDepth) DecisionLeaf(pluralityValue(examples, dataSet, random))
      else {
        val gains = attributes.map(a => (a, importance(a, examples, dataSet)))
        val best  = gains.map(_._2).max
        val a     = gains.collectFirst { case (attribute, gain) if gain >= best - 1e-12 => attribute }.get
        val branches = dataSet.values(a).map { v =>
          val exs = examples.filter(_.get(a).contains(v))
          v -> learn(exs, attributes.filterNot(_ == a), examples, depth + 1)
        }
        DecisionFork(a, branches.toMap, pluralityValue(examples, dataSet, random))
      }

    learn(dataSet.examples, dataSet.attributes, dataSet.examples, 0)
  }

  /** The most common target value among the examples, ties broken at random. */
  def pluralityValue(examples: List[Example], dataSet: DataSet, random: Random): String = {
    val counts = dataSet.targetValues.map(v => (v, examples.count(_.get(dataSet.target).contains(v))))
    val most   = counts.map(_._2).max
    val tied   = counts.collect { case (v, n) if n == most => v }
    tied(random.nextInt(tied.size))
  }

  /** The entropy, in bits, of the distribution given by the counts. */
  def entropy(counts: List[Int]): Double = {
    val total = counts.sum.toDouble
    counts.filter(_ > 0).map { n =>
      val p = n / total
      -p * math.log(p) / math.log(2.0)
    }.sum
  }

  /** The information gain of testing the attribute on the examples. */
  def importance(attribute: String, examples: List[Example], dataSet: DataSet): Double = {
    def b(exs: List[Example]): Double =
      entropy(dataSet.targetValues.map(v => exs.count(_.get(dataSet.target).contains(v))))

    val remainder = dataSet.values(attribute).map { v =>
      val exs = examples.filter(_.get(attribute).contains(v))
      exs.size.toDouble / examples.size * b(exs)
    }.sum
    b(examples) - remainder
  }
}
