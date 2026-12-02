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
    // as in the community answer: the gains at the root and at the node A2 = 1, and y = A1 and A2
    gains.map { case (_, g) => math.round(g * 1000) } must beEqualTo(List(171L, 420L, 20L))
    val below = data.examples.filter(_("A2") == "1")
    def gainIn(exs: List[Example], a: String): Double =
      entropy(exs) - List("0", "1").map { v =>
        val part = exs.filter(_(a) == v)
        if (part.isEmpty) 0.0 else part.size.toDouble / exs.size * entropy(part)
      }.sum
    List("A1", "A3").map(a => math.round(gainIn(below, a) * 1000)) must beEqualTo(List(918L, 252L))
    tree must beLike {
      case DecisionFork("A2", branches, _) =>
        branches("0") must beEqualTo(DecisionLeaf("0"))
        branches("1") must beLike {
          case DecisionFork("A1", sub, _) => (sub("0"), sub("1")) must beEqualTo((DecisionLeaf("0"), DecisionLeaf("1")))
        }
    }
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
    // as in the community answer: on each training set of 199 examples the majority is right 100 times
    examples.indices.map { i =>
      val training = examples.patch(i, Nil, 1)
      val value    = DecisionTreeLearning.pluralityValue(training, DataSet(training, List("x"), "y"), new Random(14L))
      training.count(_("y") != value).toDouble / training.size
    }.forall(err => math.abs(err - 99.0 / 199) < 1e-12) must beTrue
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
    // as in the community answer: the list built with the tie-breaking rules of the exercise, the smallest consistent
    // test first, among those the one covering the most examples, then the lower attribute indices and values
    val rows = data.examples.map(e => (List("A1", "A2", "A3", "A4") :+ "y").map(a => e(a).toInt))
    @scala.annotation.tailrec
    def decisionList(rest: List[List[Int]], rules: List[(List[(Int, Int)], Int)]): List[(List[(Int, Int)], Int)] =
      if (rest.isEmpty) rules.reverse
      else {
        val (test, matched) = (1 to 4).iterator.map { size =>
          (for {
            attrs  <- (0 until 4).toList.combinations(size).toList
            values <- List.fill(size)(List(0, 1)).foldRight(List(List.empty[Int]))((vs, acc) => for { v <- vs; r <- acc } yield v :: r)
            test    = attrs.zip(values)
            matched = rest.filter(e => test.forall { case (a, v) => e(a) == v })
            if matched.nonEmpty && matched.map(_.last).distinct.size == 1
          } yield (matched.size, attrs, values, test, matched)).sortBy(c => (-c._1, c._2.mkString(","), c._3.mkString(","))).headOption
        }.collectFirst { case Some(c) => (c._4, c._5) }.get
        decisionList(rest.filterNot(matched.contains), (test, matched.head.last) :: rules)
      }
    decisionList(rows, Nil) must beEqualTo(List(
      (List((0, 1)), 1), (List((2, 1), (3, 0)), 0), (List((1, 0)), 1), (List((3, 0)), 1), (List((0, 0)), 0)
    ))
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
    // as in the community answer: the separator is x1 x2 = 0, all four points are support vectors
    w(0) must beCloseTo(0.0, 0.05)
    w(1) must beCloseTo(-1.0, 0.05)
    svm.b must beCloseTo(0.0, 0.05)
    svm.alphas.count(_ > 1e-9) must beEqualTo(4)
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
    // as in the community answer: the hidden units compute OR and AND
    val hidden = NeuralNetwork(handMade.layers.take(1))
    xorExamples.forall { case (x, _) => hidden.predict(x) == Vector(if (x.sum >= 1) 1.0 else 0.0, if (x.sum >= 2) 1.0 else 0.0) } must
      beTrue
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
    // as in the community answer, with the perceptron of the answer (bias first, output 1 when w.x >= 0, rate 1) from
    // the weights 0.1 on the examples in their binary order: from the second epoch on, 12 of the 16 examples change the
    // weights, which come back to the same vector at the end of every epoch, right on half of the examples
    val ordered = (0 until 16).toList.map { n =>
      val bits = Vector.tabulate(4)(i => ((n >> (3 - i)) & 1).toDouble)
      (1.0 +: bits, bits.sum.toInt % 2)
    }
    def output(w: Vector[Double], x: Vector[Double]): Int = if (w.zip(x).map { case (a, b) => a * b }.sum >= 0) 1 else 0
    val epochs = Iterator.iterate(Vector.fill(5)(0.1)) { w =>
      ordered.foldLeft(w) { case (v, (x, t)) => v.zip(x).map { case (a, b) => a + (t - output(v, x)) * b } }
    }.drop(1).take(500).toList
    epochs.map(w => ordered.count { case (x, t) => output(w, x) == t } / 16.0).toSet must beEqualTo(Set(0.5))
    epochs.last.zip(List(0.1, -0.9, 0.1, 0.1, 0.1)).forall { case (a, b) => math.abs(a - b) < 1e-9 } must beTrue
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
    // as in the community answer: the information gains at the root
    def entropyOf(exs: List[List[Int]]): Double = {
      val p = exs.count(_.last == 1).toDouble / exs.size
      if (p == 0.0 || p == 1.0) 0.0 else -(p * math.log(p) + (1 - p) * math.log(1 - p)) / math.log(2.0)
    }
    (0 until 6).toList.map { a =>
      val remainder = List(0, 1).map { v =>
        val part = rows.filter(_(a) == v)
        if (part.isEmpty) 0.0 else part.size.toDouble / rows.size * entropyOf(part)
      }.sum
      math.round((entropyOf(rows) - remainder) * 1000)
    } must beEqualTo(List(408L, 15L, 61L, 15L, 15L, 15L))
    // as in the community answer: the perceptron of the answer, with the bias first, zero initial weights and output 1
    // when w.x > 0, in exact decimal arithmetic; the epoch after the last one listed is error-free (4 epochs with either
    // rate): from zero weights the rate only scales them, so the rate 1/10 gives the same epochs and one tenth of the
    // weights (the rate 0.1 in floating point leaves w.x near 1e-17 instead of 0, and takes 9 epochs)
    def perceptron(rate: BigDecimal): (Vector[BigDecimal], Int) = {
      val examples = rows.map(r => (BigDecimal(1) +: r.init.map(BigDecimal(_)).toVector, r.last))
      def output(w: Vector[BigDecimal], x: Vector[BigDecimal]): Int = if (w.zip(x).map { case (a, b) => a * b }.sum > 0) 1 else 0
      @scala.annotation.tailrec
      def loop(w: Vector[BigDecimal], epochs: Int): (Vector[BigDecimal], Int) = {
        val next = examples.foldLeft(w) { case (v, (x, t)) => v.zip(x).map { case (a, b) => a + rate * (t - output(v, x)) * b } }
        if (examples.forall { case (x, t) => output(next, x) == t } || epochs >= 1000) (next, epochs + 1) else loop(next, epochs + 1)
      }
      loop(Vector.fill(7)(BigDecimal(0)), 0)
    }
    val (w1, epochs1) = perceptron(BigDecimal(1))
    (w1, epochs1) must beEqualTo((Vector(0, 2, 0, 1, -1, -2, 1).map(BigDecimal(_)), 3))
    val (w01, epochs01) = perceptron(BigDecimal("0.1"))
    (w01, epochs01) must beEqualTo((Vector("0", "0.2", "0", "0.1", "-0.1", "-0.2", "0.1").map(BigDecimal(_)), 3))
    // the tree of the answer: under I1 = 0, I3 and I5 tie, and the learner breaks the ties at random
    tree must beLike {
      case DecisionFork("I1", branches, _) =>
        branches("0") must beLike { case DecisionFork(a, _, _) => List("I3", "I5") must contain(a) }
        branches("1") must beLike {
          case DecisionFork("I3", sub, _) =>
            sub("1") must beEqualTo(DecisionLeaf("1"))
            sub("0") must beLike {
              case DecisionFork("I6", leaves, _) => (leaves("0"), leaves("1")) must beEqualTo((DecisionLeaf("0"), DecisionLeaf("1")))
            }
        }
    }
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
    // as in the community answer, with no biases
    def unbiased(w: Vector[Vector[Double]], a: Vector[Double]): Vector[Double] =
      w.map(row => sigmoid(row.zip(a).map { case (wi, ai) => wi * ai }.sum))
    val (h, o) = (Vector(Vector(1.0, 1.0), Vector(1.0, -1.0)), Vector(Vector(1.0, -1.0)))
    unbiased(o, unbiased(h, Vector(1.0, 1.0)))(0) must beCloseTo(0.5941, 1e-4)
    unbiased(o, unbiased(h, Vector(1.0, 0.0))) must beEqualTo(Vector(0.5))
  }

  // 18-Learning-From-Examples/ex_31
  "ch18_ex31: trained on one input with 80 outputs 1 and 20 outputs 0, the network predicts about 0.8" in {
    val input    = Vector(1.0)
    val examples = (0 until 100).toList.map(i => (input, Vector(if (i % 5 == 4) 0.0 else 1.0)))
    val network  = BackPropLearning(examples, NeuralNetwork(List(1, 1), Activation.sigmoid, new Random(31L)), 0.01, 300)
    network.predict(input)(0) must beCloseTo(0.8, 0.03)
    // as in the community answer: E(o) = 80 (1 - o)^2 + 20 o^2 has its minimum at o = 0.8
    val grid = (0 to 1000).map(_ / 1000.0)
    grid.minBy(o => 80 * (1 - o) * (1 - o) + 20 * o * o) must beCloseTo(0.8, 1e-12)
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
    // the values of scala.util.Random with these seeds; the book fixes no outcome
    selected.size must beEqualTo(2)
    errors.toList.zip(List(0.625, 0.5)).forall { case (e, x) => math.abs(e - x) < 1e-12 } must beTrue
  }

  import Exercises18Partial._

  // 18-Learning-From-Examples/ex_9
  "ch18_ex9: the greedy decision tree can have more tests than the smallest consistent one" in {
    val data = binaryDataSet(List("A1", "A2", "A3", "A4"), List(List(0, 1, 0, 0, 1), List(1, 1, 0, 0, 1), List(1, 1, 1, 0, 0), List(1, 1, 0, 1, 0)))
    val tree = DecisionTreeLearning(data, new Random(189L))
    data.examples.forall(e => tree.classify(e) == e("y")) must beTrue
    minimalForks(data.examples, data.attributes) must beEqualTo(2)
    forks(tree) must beGreaterThan(2)
    // as in the community answer: y = A1 xor A2, with A3 agreeing with y on 6 of the 8 examples
    import Exercises18Parity.gainOf
    val rows = List(List(0, 1, 1, 1), List(0, 1, 1, 1), List(1, 0, 1, 1), List(1, 0, 0, 1), List(0, 0, 0, 0), List(0, 0, 0, 0),
      List(1, 1, 0, 0), List(1, 1, 1, 0))
    (0 until 3).toList.map(a => math.round(gainOf(rows.map(_.toVector), a) * 10000)) must beEqualTo(List(0L, 0L, 1887L))
    val xorData = binaryDataSet(List("A1", "A2", "A3"), rows)
    val xorTree = DecisionTreeLearning(xorData, new Random(9L))
    xorTree must beLike { case DecisionFork("A3", branches, _) => branches.values.toList.collect { case DecisionFork(a, _, _) => a } must beEqualTo(List("A1", "A1")) }
    xorData.examples.forall(e => xorTree.classify(e) == e("y")) must beTrue
    (leaves(xorTree), depth(xorTree)) must beEqualTo((6, 3))
    minimalForks(xorData.examples, xorData.attributes) must beEqualTo(3) // A1, then A2: 4 leaves
  }

  // 18-Learning-From-Examples/ex_10
  "ch18_ex10: the tree of the three-input parity has depth 3, 8 leaves and 7 tests, the fewest possible" in {
    val rows = for { a <- List(0, 1); b <- List(0, 1); c <- List(0, 1) } yield List(a, b, c, a ^ b ^ c)
    val data = binaryDataSet(List("A1", "A2", "A3"), rows)
    val tree = DecisionTreeLearning(data, new Random(1810L))
    data.examples.forall(e => tree.classify(e) == e("y")) must beTrue
    depth(tree) must beEqualTo(3)
    leaves(tree) must beEqualTo(8)
    minimalForks(data.examples, data.attributes) must beEqualTo(7)
    // as in the community answer: 7 tests in the tree, 5 once the equal subtrees are merged into a graph
    def allForks(t: DecisionTree): List[DecisionTree] = t match {
      case f @ DecisionFork(_, branches, _) => f :: branches.values.toList.flatMap(allForks)
      case _                                => Nil
    }
    // the subtrees compared by their tests and leaves, without the defaults of the forks
    def shape(t: DecisionTree): Any = t match {
      case DecisionFork(a, b, _) => (a, b.map { case (v, sub) => v -> shape(sub) })
      case other                 => other
    }
    (allForks(tree).size, allForks(tree).map(shape).distinct.size) must beEqualTo((7, 5))
  }

  // 18-Learning-From-Examples/ex_21
  "ch18_ex21: circles and ellipses off the center are linearly separable in the squared features" in {
    val shapes: List[(Double, Double) => Double] = List(
      (x1, x2) => math.pow(x1 - 1, 2) + math.pow(x2 + 0.5, 2) - 0.64,
      (x1, x2) => 2 * math.pow(x1 - 0.5, 2) + 0.5 * math.pow(x2 - 1, 2) - 1
    )
    shapes.zipWithIndex.forall {
      case (f, k) =>
        val examples = for {
          i <- (-10 to 10).toList
          j <- (-10 to 10).toList
          x1 = i / 10.0 * 2 + 0.5
          x2 = j / 10.0 * 2 + 0.25
          if math.abs(f(x1, x2)) >= 0.1
        } yield {
          val features = Vector(x1, x2, x1 * x1, x2 * x2) ++ (if (k == 1) Vector(x1 * x2) else Vector.empty)
          (features, if (f(x1, x2) < 0) 1 else 0)
        }
        val w = LinearClassifier.perceptron(examples, 0.1, 2000)
        examples.forall { case (x, y) => LinearClassifier.threshold(w, x) == y }
    } must beTrue
    // as in the community answer: a = 1, b = -0.5, r = 1.5 give w = (a^2 + b^2 - r^2, -2a, -2b, 1, 1), and the expanded
    // ellipse, with the x1 x2 weight 0.8, on points of [-3, 3]^2 away from the curves
    val random = new Random(21L)
    val points = List.fill(400)((random.nextDouble() * 6 - 3, random.nextDouble() * 6 - 3))
    def circle(x1: Double, x2: Double): Double  = math.pow(x1 - 1, 2) + math.pow(x2 + 0.5, 2) - 2.25
    def ellipse(x1: Double, x2: Double): Double = 0.5 * math.pow(x1 - 0.5, 2) + 2 * math.pow(x2 - 0.2, 2) + 0.8 * x1 * x2 - 2
    def dot(w: List[Double], x: List[Double]): Double = w.zip(x).map { case (a, b) => a * b }.sum
    points.filter { case (a, b) => math.abs(circle(a, b)) > 0.3 }.forall {
      case (a, b) => (dot(List(-1, -2, 1, 1, 1), List(1, a, b, a * a, b * b)) < 0) == (circle(a, b) < 0)
    } must beTrue
    points.filter { case (a, b) => math.abs(ellipse(a, b)) > 0.3 }.forall {
      case (a, b) => (dot(List(-1.795, -0.5, -0.8, 0.5, 2, 0.8), List(1, a, b, a * a, b * b, a * b)) < 0) == (ellipse(a, b) < 0)
    } must beTrue
  }

  // 18-Learning-From-Examples/ex_23
  "ch18_ex23: the error of a majority vote of K independent hypotheses is the binomial tail" in {
    val random = new Random(1823L)
    (for { k <- List(5, 10, 20); eps <- List(0.1, 0.2, 0.4) } yield {
      val trials = 3000
      val wrong = List.fill(trials) {
        // each hypothesis answers 1 (right) or 0 (wrong), with a tiny random weight that breaks the ties
        val ensemble = List.fill(k) {
          val vote = if (random.nextDouble() < eps) "0" else "1"
          ((_: Map[String, String]) => vote, 1 + 1e-6 * random.nextDouble())
        }
        AdaBoost.weightedMajority(ensemble, List("1", "0"))(Map.empty) == "0"
      }.count(b => b)
      val p = majorityError(k, eps)
      math.abs(wrong.toDouble / trials - p) <= 4 * math.sqrt(p * (1 - p) / trials) + 1e-3 && p < eps
    }).forall(b => b) must beTrue
    // as in the community answer (for even K a tie is broken by a fair coin)
    (for { k <- List(5, 10, 20); eps <- List(0.1, 0.2, 0.4) } yield math.round(majorityError(k, eps) * 1e6)) must
      beEqualTo(List(8560L, 57920L, 317440L, 891L, 19581L, 266568L, 4L, 1579L, 186092L))
  }

  // 18-Learning-From-Examples/ex_29
  "ch18_ex29: two linear layers compose into a single linear layer" in {
    val random = new Random(1829L)
    val linear = Activation("linear", in => in, (_, _) => 1.0)
    val w1     = Vector.fill(4, 4)(random.nextDouble() - 0.5)
    val w2     = Vector.fill(2, 5)(random.nextDouble() - 0.5)
    // y = b2 + W2 (b1 + W1 x): the bias b2 + W2 b1 and the weights W2 W1
    val composed = w2.map { row =>
      val (b2, r) = (row.head, row.tail)
      (b2 + r.indices.map(j => r(j) * w1(j).head).sum) +: (0 until 3).toVector.map(k => r.indices.map(j => r(j) * w1(j)(k + 1)).sum)
    }
    val deep   = NeuralNetwork(List(DenseLayer(w1, linear), DenseLayer(w2, linear)))
    val single = NeuralNetwork(List(DenseLayer(composed, linear)))
    List.fill(5)(Vector.fill(3)(random.nextDouble() * 4 - 2)).forall { x =>
      deep.predict(x).zip(single.predict(x)).forall { case (a, b) => math.abs(a - b) < 1e-12 }
    } must beTrue
    // as in the community answer: n = 10 inputs and outputs, h = 2 hidden units, 2 n h = 40 weights against n^2 = 100,
    // and the product of the two layers has rank 2
    2 * 10 * 2 must beEqualTo(40)
    val (a1, a2) = (Vector.fill(2, 10)(random.nextGaussian()), Vector.fill(10, 2)(random.nextGaussian()))
    val product  = a2.map(row => (0 until 10).toVector.map(j => row(0) * a1(0)(j) + row(1) * a1(1)(j)))
    def rank(m: Vector[Vector[Double]]): Int = {
      @scala.annotation.tailrec
      def loop(rows: List[Vector[Double]], col: Int, r: Int): Int =
        if (rows.isEmpty || col >= m.head.size) r
        else rows.find(row => math.abs(row(col)) > 1e-9) match {
          case None => loop(rows, col + 1, r)
          case Some(pivot) =>
            val rest = rows.filterNot(_ eq pivot).map(row => row.zip(pivot).map { case (x, p) => x - row(col) / pivot(col) * p })
            loop(rest, col + 1, r + 1)
        }
      loop(m.toList, 0, 0)
    }
    (product.flatten.size, rank(product)) must beEqualTo((100, 2))
  }

  // 18-Learning-From-Examples/ex_33
  "ch18_ex33: three points of the plane are separable with any labels, the four of XOR are not" in {
    val three = List(Vector(0.0, 0.0), Vector(1.0, 0.0), Vector(0.0, 1.0))
    (for { a <- List(0, 1); b <- List(0, 1); c <- List(0, 1) } yield List(a, b, c)).forall { labels =>
      val examples = three.zip(labels)
      val w        = LinearClassifier.perceptron(examples, 0.1, 1000)
      examples.forall { case (x, y) => LinearClassifier.threshold(w, x) == y }
    } must beTrue
    val four = for { a <- List(0.0, 1.0); b <- List(0.0, 1.0) } yield (Vector(a, b), if (a != b) 1 else 0)
    val w    = LinearClassifier.perceptron(four, 0.1, 500)
    four.forall { case (x, y) => LinearClassifier.threshold(w, x) == y } must beFalse
    // as in the community answer: 4 non-coplanar points in space are always separable, while the bipyramid with the
    // apexes positive and the middle triangle negative is not
    val tetrahedron = List(Vector(0.0, 0.0, 0.0), Vector(1.0, 0.0, 0.0), Vector(0.0, 1.0, 0.0), Vector(0.0, 0.0, 1.0))
    (0 until 16).forall(bits => separable(tetrahedron.zipWithIndex.map { case (x, i) => (x, bits >> i & 1) })) must beTrue
    val bipyramid = List(Vector(0.0, 0.0, 1.0), Vector(0.0, 0.0, -1.0), Vector(1.0, 0.0, 0.0), Vector(-1.0, 1.0, 0.0),
      Vector(-1.0, -1.0, 0.0))
    separable(bipyramid.zip(List(1, 1, 0, 0, 0))) must beFalse
    // and a point inside the triangle of the other three, labelled differently from them
    separable(List(Vector(0.0, 0.0), Vector(3.0, 0.0), Vector(0.0, 3.0), Vector(1.0, 1.0)).zip(List(0, 0, 0, 1))) must beFalse
  }

  // 18-Learning-From-Examples/ex_11
  "ch18_ex11: chi-squared pruning top down stops at once on XOR, while pruning bottom up keeps the tree" in {
    import Exercises18Parity._
    val examples = List.fill(10)(for { a <- List(0, 1); b <- List(0, 1) } yield Vector(a, b, a ^ b)).flatten
    gainOf(examples, 0) must beCloseTo(0.0, 1e-12)
    gainOf(examples, 1) must beCloseTo(0.0, 1e-12)
    chi2Tree(examples, List(0, 1), topDown = true) must beLike { case Leaf(_) => ok }
    val bottomUp = chi2Tree(examples, List(0, 1), topDown = false)
    treeDepth(bottomUp) must beEqualTo(2)
    examples.forall(e => classify(bottomUp, e) == e.last) must beTrue
    // as in the community answer: Delta = 0 at the root, Delta = 20 at each node below it
    (chi2Deviation(examples, 0), chi2Deviation(examples, 1)) must beEqualTo((0.0, 0.0))
    List(0, 1).map(a => chi2Deviation(examples.filter(_(0) == a), 1)) must beEqualTo(List(20.0, 20.0))
  }

  // 18-Learning-From-Examples/ex_12
  "ch18_ex12: classifying with missing values weighs the branches, and the weights sum to 1" in {
    import Exercises18Parity.classifyWithMissing
    val data     = Restaurant.dataSet
    val tree     = DecisionTreeLearning(data, new Random(1812L))
    val examples = data.examples
    examples.forall(e => classifyWithMissing(tree, e, examples, data.target) == Map(tree.classify(e) -> 1.0)) must beTrue
    val random = new Random(12L)
    examples.forall { e =>
      val damaged = random.shuffle(data.attributes).take(3).foldLeft(e)(_ - _)
      math.abs(classifyWithMissing(tree, damaged, examples, data.target).values.sum - 1) < 1e-9
    } must beTrue
    // as in the community answer: with the tree of figure 18.6, X1 with Patrons missing is Yes with weight 10/12 (the
    // Some branch, and the Full branch through Hungry and French)
    def leaf(v: String): DecisionTree = DecisionLeaf(v)
    val figure186 = DecisionFork("Patrons", Map("None" -> leaf("No"), "Some" -> leaf("Yes"),
      "Full" -> DecisionFork("Hungry", Map("No" -> leaf("No"), "Yes" -> DecisionFork("Type", Map("French" -> leaf("Yes"),
        "Italian" -> leaf("No"), "Thai" -> DecisionFork("Fri/Sat", Map("No" -> leaf("No"), "Yes" -> leaf("Yes")), "No"),
        "Burger" -> leaf("Yes")), "Yes")), "No")), "Yes")
    examples.forall(e => figure186.classify(e) == e(data.target)) must beTrue
    val weights = classifyWithMissing(figure186, examples.head - "Patrons", examples, data.target)
    weights("Yes") must beCloseTo(5.0 / 6, 1e-12)
    weights("No") must beCloseTo(1.0 / 6, 1e-12)
    // five attributes tie at the Full node: Hungry, Price, Reservation, Type and WaitEstimate
    def gainAt(exs: List[Map[String, String]], a: String): Double = {
      import Exercises18Parity.entropy
      def h(part: List[Map[String, String]]): Double = entropy(part.groupBy(_(data.target)).values.map(_.size))
      h(exs) - exs.groupBy(_(a)).values.map(part => part.size.toDouble / exs.size * h(part)).sum
    }
    val full = examples.filter(_("Patrons") == "Full")
    data.attributes.filter(a => math.abs(gainAt(full, a) - gainAt(full, "Hungry")) < 1e-12) must
      beEqualTo(List("Hungry", "Price", "Reservation", "Type", "WaitEstimate"))
    // as in the community answer: the gain of Patrons with the value of X1 missing
    import Exercises18Parity.entropy
    def weightedEntropy(p: Map[String, Double]): Double = {
      val total = p.values.sum
      p.values.filter(_ > 0).map { x => val q = x / total; -q * math.log(q) / math.log(2.0) }.sum
    }
    def remainder(parts: Iterable[Map[String, Double]]): Double =
      parts.map(p => p.values.sum / examples.size * weightedEntropy(p)).sum
    val classes = examples.map(_(data.target)).distinct
    val before  = entropy(classes.map(c => examples.count(_(data.target) == c)))
    val patrons = examples.map(_("Patrons")).distinct
    val plain   = patrons.map(v => classes.map(c => c -> examples.count(e => e("Patrons") == v && e(data.target) == c).toDouble).toMap)
    math.abs(before - remainder(plain) - 0.5409) must beLessThan(1e-4)
    val known   = examples.tail
    val weighted = patrons.map { v =>
      classes.map { c =>
        c -> ((examples.head(data.target) match {
          case `c` => known.count(_("Patrons") == v).toDouble / known.size
          case _   => 0.0
        }) + known.count(e => e("Patrons") == v && e(data.target) == c))
      }.toMap
    }
    math.abs(before - remainder(weighted) - 0.3989) must beLessThan(1e-4)
  }

  // 18-Learning-From-Examples/ex_13
  "ch18_ex13: the information gain chooses a unique identifier, the gain ratio does not" in {
    import Exercises18Parity._
    val data     = Restaurant.dataSet
    val values   = (data.attributes :+ data.target).map(a => a -> data.values(a)).toMap
    val examples = data.examples.zipWithIndex.map {
      case (e, i) => Vector(i) ++ (data.attributes :+ data.target).map(a => values(a).indexOf(e(a)))
    }
    val attributes = (0 to data.attributes.size).toList
    id3(examples, attributes, gainOf) must beLike { case Fork(0, _) => ok }
    id3(examples, attributes, gainRatio) must beLike { case Fork(a, _) => a must not(beEqualTo(0)) }
    // as in the community answer: the ID has gain 1 but ratio 1/log2(12); Patrons wins on the ratio, and the ID comes
    // back below it, in the Full branch
    val patrons = 1 + data.attributes.indexOf("Patrons")
    gainRatio(examples, 0) must beCloseTo(1 / (math.log(12) / math.log(2)), 1e-12)
    gainRatio(examples, patrons) must beCloseTo(0.3707, 1e-4)
    id3(examples, attributes, gainRatio) must beLike {
      case Fork(a, branches) =>
        a must beEqualTo(patrons)
        branches(values("Patrons").indexOf("Full")) must beLike { case Fork(b, _) => b must beEqualTo(0) }
    }
  }

  // 18-Learning-From-Examples/ex_5
  "ch18_ex5: on F = (A and B) or (not A and C) the greedy tree splits on B or C and has 6 leaves" in {
    val rows = (for { a <- List(0, 1); b <- List(0, 1); c <- List(0, 1) } yield List(a, b, c, if ((a == 1 && b == 1) || (a == 0 && c == 1)) 1 else 0))
    val data = binaryDataSet(List("A", "B", "C"), List.fill(4)(rows).flatten)
    val tree = DecisionTreeLearning(data, new Random(5L))
    tree must beLike { case DecisionFork(attribute, _, _) => List("B", "C") must contain(attribute) } // as in the community answer: A has gain 0
    leaves(tree) must beEqualTo(6) // as in the community answer, against 4 for the tree rooted at A
    data.examples.forall(e => tree.classify(e) == e("y")) must beTrue
  }

  // 18-Learning-From-Examples/ex_6
  "ch18_ex6: the constant prediction of least absolute error is the majority, of least squared error the mean" in {
    List((3, 1), (1, 4), (2, 2), (7, 3)).forall {
      case (p, n) =>
        val grid     = (0 to 10000).map(_ / 10000.0)
        val absolute = grid.map(x => p * (1 - x) + n * x)
        val squared  = grid.map(x => p * (1 - x) * (1 - x) + n * x * x)
        math.abs(absolute.min - math.min(p, n)) < 1e-9 && // as in the community answer
        math.abs(grid(squared.indexOf(squared.min)) - p.toDouble / (p + n)) < 1e-4 && // as in the community answer
        math.abs(squared.min - p * n.toDouble / (p + n)) < 1e-6 * p * n / (p + n) // as in the community answer
    } must beTrue
  }

  // 18-Learning-From-Examples/ex_15
  "ch18_ex15: the number of random examples that makes a contradiction more likely than not grows as 2^(n/2)" in {
    // the smallest m with P(contradiction among m random examples) >= 1/2, tracking the distribution of the number of
    // distinct inputs seen without contradiction
    def examplesToContradiction(n: Int): Int = {
      val size = math.pow(2, n.toDouble)
      @scala.annotation.tailrec
      def loop(dist: Map[Int, Double], m: Int): Int =
        if (1 - dist.values.sum >= 0.5) m
        else
          loop(dist.toList.flatMap { case (k, p) => List((k + 1) -> p * (size - k) / size, k -> p * k / size / 2) }
            .groupMapReduce(_._1)(_._2)(_ + _), m + 1)
      loop(Map(0 -> 1.0), 0)
    }
    List(4 -> ((8, 6.7)), 6 -> ((14, 13.3)), 8 -> ((28, 26.6)), 10 -> ((54, 53.3)), 12 -> ((108, 106.6)), 16 -> ((427, 426.3)),
      20 -> ((1706, 1705.1))).forall {
      case (n, (exact, approx)) =>
        examplesToContradiction(n) == exact && // as in the community answer
        math.round(math.sqrt(math.pow(2, n + 2.0) * math.log(2)) * 10) / 10.0 == approx // as in the community answer
    } must beTrue
  }

  // 18-Learning-From-Examples/ex_17
  "ch18_ex17: the tree of A or B has 3 leaves, and a decision list of 2 tests represents it" in {
    val data = binaryDataSet(List("A", "B"), for { a <- List(0, 1); b <- List(0, 1) } yield List(a, b, a | b))
    leaves(DecisionTreeLearning(data, new Random(17L))) must beEqualTo(3) // as in the community answer
    val decisionList: List[(Map[String, String] => Boolean, String)] =
      List((e => e("A") == "0" && e("B") == "0", "0"), (_ => true, "1"))
    data.examples.forall(e => decisionList.find(_._1(e)).map(_._2).contains(e("y"))) must beTrue // as in the community answer
  }

  /** The median, the least total absolute error over a grid of step 0.001, its minimizer, the sum and the mean. */
  def absoluteLoss(ys: List[Int]): (Int, Double, Double, Int, Double) = {
    val grid   = (0 to 120000).map(_ / 1000.0)
    val losses = grid.map(c => ys.map(y => math.abs(y - c)).sum)
    val best   = losses.indexOf(losses.min)
    (ys.sorted.apply(ys.size / 2), grid(best), losses(best), ys.sum, math.round(ys.sum.toDouble / ys.size * 100) / 100.0)
  }

  // 18-Learning-From-Examples/ex_19
  "ch18_ex19: the median 7 minimizes the absolute loss of 7, 6, 8, 4, 7, 11, 100, while the mean is 20.43" in {
    val (median, minimizer, loss, sum, mean) = absoluteLoss(List(7, 6, 8, 4, 7, 11, 100))
    (median, minimizer, math.round(loss)) must beEqualTo((7, 7.0, 102L)) // as in the community answer
    (sum, mean) must beEqualTo((143, 20.43)) // as in the community answer
  }

  // 18-Learning-From-Examples/ex_20
  "ch18_ex20: the median 8 minimizes the absolute loss of 4, 2, 8, 4, 9, 11, 100, while the mean is 19.71" in {
    val (median, minimizer, loss, sum, mean) = absoluteLoss(List(4, 2, 8, 4, 9, 11, 100))
    (median, minimizer, math.round(loss)) must beEqualTo((8, 8.0, 110L)) // as in the community answer
    (sum, mean) must beEqualTo((138, 19.71)) // as in the community answer
  }

  // 18-Learning-From-Examples/ex_26
  "ch18_ex26: there are 4, 14 and 104 threshold functions of 1, 2 and 3 Boolean inputs" in {
    def thresholdFunctions(n: Int): Int = {
      val inputs = (0 until (1 << n)).toList.map(i => Vector.tabulate(n)(k => ((i >> k) & 1).toDouble))
      (0 until (1 << (1 << n))).count(f => separable(inputs.zipWithIndex.map { case (x, i) => (x, (f >> i) & 1) }))
    }
    List(1, 2, 3).map(thresholdFunctions) must beEqualTo(List(4, 14, 104)) // as in the community answer
  }

  // 18-Learning-From-Examples/ex_28
  "ch18_ex28: the derivatives of log p and log(1 - p) for the logistic output are (1 - p) x and -p x" in {
    val random = new Random(28L)
    def sigmoid(z: Double): Double = 1.0 / (1.0 + math.exp(-z))
    List.fill(20) {
      val w                         = Vector.fill(4)(random.nextGaussian())
      val x                         = 1.0 +: Vector.fill(3)(random.nextGaussian())
      def p(v: Vector[Double]): Double = sigmoid(v.zip(x).map { case (a, b) => a * b }.sum)
      val h                         = 1e-6
      (0 until 4).forall { i =>
        val (plus, minus) = (w.updated(i, w(i) + h), w.updated(i, w(i) - h))
        val dLogP         = (math.log(p(plus)) - math.log(p(minus))) / (2 * h)
        val dLog1MinusP   = (math.log(1 - p(plus)) - math.log(1 - p(minus))) / (2 * h)
        def close(a: Double, b: Double): Boolean = math.abs(a - b) <= math.max(1e-5 * math.abs(b), 1e-8)
        close(dLogP, (1 - p(w)) * x(i)) && close(dLog1MinusP, -p(w) * x(i)) // as in the community answer
      }
    }.forall(identity) must beTrue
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

/** Helpers of the exercises of chapter 18. */
object Exercises18Partial {

  def forks(tree: DecisionTree): Int = tree match {
    case DecisionFork(_, branches, _) => 1 + branches.values.map(forks).sum
    case _                            => 0
  }

  def leaves(tree: DecisionTree): Int = tree match {
    case DecisionFork(_, branches, _) => branches.values.map(leaves).sum
    case _                            => 1
  }

  def depth(tree: DecisionTree): Int = tree match {
    case DecisionFork(_, branches, _) => 1 + branches.values.map(depth).max
    case _                            => 0
  }

  /** The fewest tests of a tree consistent with the examples, by trying every attribute at every node. */
  def minimalForks(examples: List[Map[String, String]], attributes: List[String]): Int =
    if (examples.map(_("y")).distinct.size <= 1) 0
    else if (attributes.isEmpty) 1000
    else
      attributes.map { a =>
        1 + examples.groupBy(_(a)).values.map(group => minimalForks(group, attributes.filterNot(_ == a))).sum
      }.min

  /** The probability that the weighted majority of k hypotheses, each wrong with probability eps, is wrong: more
    * than half of them wrong, or half and a lost tie.
    */
  def majorityError(k: Int, eps: Double): Double = {
    def binomial(n: Int, m: Int): Double = (1 to m).foldLeft(1.0)((acc, i) => acc * (n - m + i) / i)
    def p(m: Int): Double                = binomial(k, m) * math.pow(eps, m.toDouble) * math.pow(1 - eps, (k - m).toDouble)
    (0 to k).filter(2 * _ > k).map(p).sum + (if (k % 2 == 0) 0.5 * p(k / 2) else 0.0)
  }
}

/** Decision trees on examples given as vectors of integer values, the target last, for chapter 18. */
object Exercises18Parity {

  sealed trait Tree
  final case class Leaf(value: Int)                           extends Tree
  final case class Fork(attribute: Int, branches: Map[Int, Tree]) extends Tree

  def classify(tree: Tree, e: Vector[Int]): Int = tree match {
    case Leaf(v)                 => v
    case Fork(a, branches)       => classify(branches(e(a)), e)
  }

  def treeDepth(tree: Tree): Int = tree match {
    case Leaf(_)           => 0
    case Fork(_, branches) => 1 + branches.values.map(treeDepth).max
  }

  def entropy(counts: Iterable[Int]): Double = {
    val total = counts.sum.toDouble
    counts.filter(_ > 0).map { c => val p = c / total; -p * math.log(p) / math.log(2.0) }.sum
  }

  def gainOf(examples: List[Vector[Int]], attribute: Int): Double = {
    def h(exs: List[Vector[Int]]): Double = entropy(exs.groupBy(_.last).values.map(_.size))
    h(examples) - examples.groupBy(_(attribute)).values.map(s => s.size.toDouble / examples.size * h(s)).sum
  }

  def gainRatio(examples: List[Vector[Int]], attribute: Int): Double = {
    val intrinsic = entropy(examples.groupBy(_(attribute)).values.map(_.size))
    if (intrinsic > 0) gainOf(examples, attribute) / intrinsic else 0.0
  }

  private def majority(exs: List[Vector[Int]]): Tree = Leaf(exs.groupBy(_.last).maxBy(g => (g._2.size, -g._1))._1)

  /** Decision tree learning with chi-squared pruning: refusing a split whose deviation is not significant (top
    * down), or growing the whole tree and then cutting the insignificant splits whose children are all leaves.
    */
  /** The total deviation Delta of a split from the class proportions of its parent. */
  def chi2Deviation(exs: List[Vector[Int]], a: Int): Double = {
    val classes = exs.map(_.last).distinct
    val total   = classes.map(c => c -> exs.count(_.last == c)).toMap
    exs.groupBy(_(a)).values.map { part =>
      classes.map { c =>
        val expected = total(c) * part.size.toDouble / exs.size
        if (expected > 0) math.pow(part.count(_.last == c) - expected, 2) / expected else 0.0
      }.sum
    }.sum
  }

  def chi2Tree(examples: List[Vector[Int]], attributes: List[Int], topDown: Boolean, critical: Double = 3.841): Tree = {
    val classes = examples.map(_.last).distinct
    def deviation(exs: List[Vector[Int]], a: Int): Double = {
      val total = classes.map(c => c -> exs.count(_.last == c)).toMap
      exs.groupBy(_(a)).values.map { part =>
        classes.map { c =>
          val expected = total(c) * part.size.toDouble / exs.size
          if (expected > 0) math.pow(part.count(_.last == c) - expected, 2) / expected else 0.0
        }.sum
      }.sum
    }
    def grow(exs: List[Vector[Int]], attrs: List[Int]): Tree =
      if (exs.map(_.last).distinct.size == 1 || attrs.isEmpty) majority(exs)
      else {
        val a = attrs.maxBy(gainOf(exs, _))
        if (topDown && deviation(exs, a) < critical) majority(exs)
        else {
          val fork = Fork(a, exs.groupBy(_(a)).map { case (v, part) => v -> grow(part, attrs.filterNot(_ == a)) })
          if (!topDown && fork.branches.values.forall(_.isInstanceOf[Leaf]) && deviation(exs, a) < critical) majority(exs)
          else fork
        }
      }
    grow(examples, attributes)
  }

  def id3(examples: List[Vector[Int]], attributes: List[Int], criterion: (List[Vector[Int]], Int) => Double): Tree =
    if (examples.map(_.last).distinct.size == 1 || attributes.isEmpty) Leaf(examples.head.last)
    else {
      val a = attributes.maxBy(criterion(examples, _))
      Fork(a, examples.groupBy(_(a)).map { case (v, part) => v -> id3(part, attributes.filterNot(_ == a), criterion) })
    }

  /** The weights of the classes of an example with missing values: at a test of a missing attribute every branch is
    * followed, weighted by the frequency of its value among the training examples that reach the test.
    */
  def classifyWithMissing(tree: DecisionTree, example: Map[String, String], examples: List[Map[String, String]], target: String)
      : Map[String, Double] = tree match {
    case DecisionFork(attribute, branches, _) =>
      example.get(attribute) match {
        case Some(v) => classifyWithMissing(branches(v), example, examples.filter(_.get(attribute).contains(v)), target)
        case None =>
          branches.toList.flatMap {
            case (v, sub) =>
              val reaching = examples.filter(_.get(attribute).contains(v))
              if (reaching.isEmpty) Nil
              else classifyWithMissing(sub, example, reaching, target).toList.map { case (c, w) => (c, w * reaching.size / examples.size) }
          }.groupMapReduce(_._1)(_._2)(_ + _)
      }
    case leaf => Map(leaf.classify(example) -> 1.0)
  }
}
