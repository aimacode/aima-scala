package aima.core.exercises

import aima.core.learning.DataSet.Example
import aima.core.learning.neural.{Activation, BackPropLearning, DenseLayer, NeuralNetwork}
import aima.core.learning._
import aima.core.multiagent.LinearProgram
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * Tests of the exercises of chapter 18 (Learning from Examples) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises18Spec extends Specification {
  import Exercises18Spec._

  // 18-Learning-From-Examples/ex_8
  "ch18_ex8: the decision tree fits the five examples and splits first on the attribute of largest gain" in {
    val data = binaryDataSet(
      List("A1", "A2", "A3"),
      List(List(1, 0, 0, 0), List(1, 0, 1, 0), List(0, 1, 0, 0), List(1, 1, 1, 1), List(1, 1, 0, 1))
    )
    val tree = DecisionTreeLearning(data, new Random(8L))
    data.examples.forall(e => tree.classify(e) == e("y")) must beTrue
    // the gains computed here from the entropies of the splits
    def entropy(exs: List[Example]): Double = {
      val p = exs.count(_("y") == "1").toDouble / exs.size
      if (p == 0.0 || p == 1.0) 0.0 else -(p * math.log(p) + (1 - p) * math.log(1 - p)) / math.log(2.0)
    }
    val gains = data.attributes.map { a =>
      val remainder = List("0", "1").map { v =>
        val exs = data.examples.filter(_(a) == v)
        if (exs.isEmpty) 0.0 else exs.size.toDouble / data.examples.size * entropy(exs)
      }.sum
      a -> (entropy(data.examples) - remainder)
    }
    val best = gains.maxBy(_._2)._1
    best must beEqualTo("A2")
    tree must beLike { case DecisionFork(attribute, _, _) => attribute must beEqualTo(best) }
  }

  // 18-Learning-From-Examples/ex_14
  "ch18_ex14: leave-one-out cross-validation of the majority classifier on 100 + 100 examples is always wrong" in {
    val examples = List.tabulate(200)(i => Map("x" -> i.toString, "y" -> (if (i % 2 == 0) "pos" else "neg")))
    val data     = DataSet(examples, List("x"), "y")
    val majority: ModelSelection.Learner = (_, training) => {
      val value = DecisionTreeLearning.pluralityValue(training.examples, training, new Random(14L))
      (_: Example) => value
    }
    ModelSelection.crossValidation(majority, 1, data, 200) must beCloseTo(1.0, 1e-12)
  }

  // 18-Learning-From-Examples/ex_16
  "ch18_ex16: the decision list learned from the eight examples classifies all of them" in {
    val data = binaryDataSet(
      List("A1", "A2", "A3", "A4"),
      List(
        List(1, 0, 0, 0, 1),
        List(1, 0, 1, 1, 1),
        List(0, 1, 0, 0, 1),
        List(0, 1, 1, 0, 0),
        List(1, 1, 0, 1, 1),
        List(0, 1, 0, 1, 0),
        List(0, 0, 1, 1, 1),
        List(0, 0, 1, 0, 0)
      )
    )
    val list = DecisionListLearning(data, 3, "0")
    list.exists(l => data.examples.forall(e => l.classify(e) == e("y"))) must beTrue
  }

  // 18-Learning-From-Examples/ex_22
  "ch18_ex22: a linear SVM separates XOR mapped to (x1, x1 x2) with margin 1" in {
    val xor = List((Vector(-1.0, 1.0), 1), (Vector(1.0, -1.0), 1), (Vector(1.0, 1.0), -1), (Vector(-1.0, -1.0), -1))
    val mapped = xor.map { case (x, y) => (Vector(x(0), x(0) * x(1)), y) }
    val svm    = SupportVectorMachine.train(mapped, new Random(22L), c = 10.0, maxPasses = 50)
    mapped.forall { case (x, y) => svm.classify(x) == y } must beTrue
    // w = sum of alpha_j y_j x_j, and the geometric margin of each point is y (w . x + b) / |w|
    val w = Vector(0, 1).map(k => svm.examples.indices.map(j => svm.alphas(j) * svm.labels(j) * svm.examples(j)(k)).sum)
    val norm    = math.sqrt(w.map(v => v * v).sum)
    val margins = mapped.map { case (x, y) => y * svm.score(x) / norm }
    margins.min must beCloseTo(1.0, 0.05)
  }

  // 18-Learning-From-Examples/ex_24
  "ch18_ex24: a two-layer network of threshold units computes XOR, and back-propagation learns it" in {
    val step     = Activation("step", in => if (in >= 0.0) 1.0 else 0.0, (_, _) => 0.0)
    val handMade = NeuralNetwork(
      List(
        DenseLayer(Vector(Vector(-0.5, 1.0, 1.0), Vector(-1.5, 1.0, 1.0)), step),
        DenseLayer(Vector(Vector(-0.5, 1.0, -1.0)), step)
      )
    )
    xorExamples.forall { case (x, y) => handMade.predict(x) == y } must beTrue
    val learned = (1 to 5).exists { seed =>
      val network = BackPropLearning(
        xorExamples,
        NeuralNetwork(List(2, 4, 1), Activation.sigmoid, new Random(seed.toLong)),
        learningRate = 1.0,
        epochs = 3000
      )
      xorExamples.forall { case (x, y) => math.round(network.predict(x)(0)).toDouble == y(0) }
    }
    learned must beTrue
  }

  // 18-Learning-From-Examples/ex_25
  "ch18_ex25: a perceptron never classifies all 16 examples of four-input parity" in {
    val parity = (0 until 16).toList.map { n =>
      val x = Vector.tabulate(4)(i => ((n >> i) & 1).toDouble)
      (x, (x.sum.toInt % 2))
    }
    def correct(w: Vector[Double]): Int = parity.count { case (x, y) => LinearClassifier.threshold(w, x) == y }
    // the perceptron rule from the weights 0.1, epoch after epoch
    val weights = Iterator.iterate(Vector.fill(5)(0.1)) { w =>
      parity.foldLeft(w) {
        case (current, (x, y)) =>
          val error = y - LinearClassifier.threshold(current, x)
          current.zip(1.0 +: x).map { case (wi, xi) => wi + 0.1 * error * xi }
      }
    }.take(200).toList
    weights.forall(w => correct(w) < 16) must beTrue
    correct(LinearClassifier.perceptron(parity, 0.1, 1000)) must beLessThan(16)
  }

  // 18-Learning-From-Examples/ex_27
  "ch18_ex27: the tree fits the 14 examples, and the perceptron does exactly when they are linearly separable" in {
    val columns = List(
      List(1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0),
      List(0, 0, 0, 1, 1, 0, 0, 1, 1, 0, 1, 0, 1, 1),
      List(1, 1, 1, 0, 1, 0, 0, 1, 1, 0, 0, 0, 1, 1),
      List(0, 1, 0, 0, 1, 0, 0, 1, 0, 1, 1, 1, 0, 1),
      List(0, 0, 1, 1, 0, 1, 1, 0, 1, 1, 0, 0, 1, 0),
      List(0, 0, 0, 1, 0, 1, 0, 1, 1, 0, 1, 1, 1, 0),
      List(1, 1, 1, 1, 1, 1, 0, 1, 0, 0, 0, 0, 0, 0)
    )
    val rows = columns.transpose
    val data = binaryDataSet((1 to 6).toList.map(i => s"I$i"), rows)
    val tree = DecisionTreeLearning(data, new Random(27L))
    data.examples.forall(e => tree.classify(e) == e("y")) must beTrue
    val numeric = rows.map(r => (r.init.map(_.toDouble).toVector, r.last))
    val w       = LinearClassifier.perceptron(numeric, 0.1, 2000)
    val perfect = numeric.forall { case (x, y) => LinearClassifier.threshold(w, x) == y }
    perfect must beEqualTo(separable(numeric))
  }

  // 18-Learning-From-Examples/ex_30
  "ch18_ex30: the forward pass of a network is the matrix computation layer by layer" in {
    val w1      = Vector(Vector(0.1, -0.4, 0.3), Vector(-0.2, 0.5, 0.7))
    val w2      = Vector(Vector(0.3, -0.6, 0.9))
    val network = NeuralNetwork(List(DenseLayer(w1, Activation.sigmoid), DenseLayer(w2, Activation.sigmoid)))
    def sigmoid(z: Double): Double = 1.0 / (1.0 + math.exp(-z))
    def layer(w: Vector[Vector[Double]], a: Vector[Double]): Vector[Double] =
      w.map(row => sigmoid(row.zip(1.0 +: a).map { case (wi, ai) => wi * ai }.sum))
    List(Vector(0.0, 0.0), Vector(1.0, -1.0), Vector(0.5, 2.0)).forall { x =>
      math.abs(network.predict(x)(0) - layer(w2, layer(w1, x))(0)) < 1e-12
    } must beTrue
  }

  // 18-Learning-From-Examples/ex_31
  "ch18_ex31: trained on one input with 80 outputs 1 and 20 outputs 0, the network predicts about 0.8" in {
    val input    = Vector(1.0)
    val examples = (0 until 100).toList.map(i => (input, Vector(if (i % 5 == 4) 0.0 else 1.0)))
    val network  = BackPropLearning(examples, NeuralNetwork(List(1, 1), Activation.sigmoid, new Random(31L)), 0.01, 300)
    network.predict(input)(0) must beCloseTo(0.8, 0.03)
  }

  // 18-Learning-From-Examples/ex_32
  "ch18_ex32: model selection on the restaurant data returns the size of lowest cross-validation error" in {
    // the restaurant attributes are categorical, so the size is the depth of a decision tree
    val learner: ModelSelection.Learner = (size, data) => {
      val tree = DecisionTreeLearning(data, new Random(32L), size)
      (e: Example) => tree.classify(e)
    }
    val data     = Restaurant.dataSet
    val selected = ModelSelection(learner, data, 4, new Random(320L), maxSize = 5)
    // the same split as the selection, and the errors of the sizes it evaluates
    val shuffled = new Random(320L).shuffle(data.examples)
    val training = data.withExamples(shuffled.drop(math.round(0.25 * shuffled.size).toInt))
    val errors   = (1 to selected.size).map(size => ModelSelection.crossValidation(learner, size, training, 4))
    errors(selected.size - 1) must beCloseTo(errors.min, 1e-12)
  }
}

object Exercises18Spec {

  /** A data set of 0/1 attributes, whose last column is the target y. */
  def binaryDataSet(attributes: List[String], rows: List[List[Int]]): DataSet =
    DataSet(rows.map(r => (attributes :+ "y").zip(r.map(_.toString)).toMap), attributes, "y")

  val xorExamples: List[(Vector[Double], Vector[Double])] = List(
    (Vector(0.0, 0.0), Vector(0.0)),
    (Vector(0.0, 1.0), Vector(1.0)),
    (Vector(1.0, 0.0), Vector(1.0)),
    (Vector(1.0, 1.0), Vector(0.0))
  )

  /**
   * Whether the examples are linearly separable: max t subject to y (w . x + b) &ge; t with the weights in [-1, 1]
   * is positive, as a linear program in w+ and w- with w = w+ - w-.
   */
  def separable(examples: List[(Vector[Double], Int)]): Boolean = {
    val n = examples.head._1.size + 1
    val margins = examples.map {
      case (x, y) =>
        val sign = if (y == 1) 1.0 else -1.0
        val xb   = 1.0 +: x
        (xb.map(-sign * _) ++ xb.map(sign * _)) :+ 1.0
    }
    val bounds = (0 to 2 * n).toList.map(k => Vector.tabulate(2 * n + 1)(j => if (j == k) 1.0 else 0.0))
    val a      = (margins ++ bounds).toVector
    val b      = Vector.fill(margins.size)(0.0) ++ Vector.fill(bounds.size)(1.0)
    val c      = Vector.fill(2 * n)(0.0) :+ 1.0
    LinearProgram.maximize(c, a, b).value > 1e-9
  }
}
