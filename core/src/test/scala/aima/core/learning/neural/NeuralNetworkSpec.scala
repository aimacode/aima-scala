package aima.core.learning.neural

import aima.core.learning.Iris
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * @author Donato Meoli
 */
class NeuralNetworkSpec extends Specification {

  val tests: List[(Vector[Double], String)] = List(
    Vector(5.0, 3.1, 0.9, 0.1) -> "setosa",
    Vector(5.1, 3.5, 1.0, 0.0) -> "setosa",
    Vector(4.9, 3.3, 1.1, 0.1) -> "setosa",
    Vector(6.0, 3.0, 4.0, 1.1) -> "versicolor",
    Vector(6.1, 2.2, 3.5, 1.0) -> "versicolor",
    Vector(5.9, 2.5, 3.3, 1.1) -> "versicolor",
    Vector(7.5, 4.1, 6.2, 2.3) -> "virginica",
    Vector(7.3, 4.0, 6.1, 2.4) -> "virginica",
    Vector(7.0, 3.3, 6.1, 2.5) -> "virginica"
  )

  def accuracy(h: Vector[Double] => String, examples: List[(Vector[Double], String)]): Double =
    examples.count { case (x, t) => h(x) == t }.toDouble / examples.size

  val encoded: List[(Vector[Double], Vector[Double])] =
    Iris.numbered.map { case (x, c) => (x, BackPropLearning.oneHot(c, Iris.classes.size)) }

  def classifier(network: NeuralNetwork): Vector[Double] => String = { x =>
    val output = network.predict(x)
    Iris.classes(output.indices.maxBy(output))
  }

  "Back-propagation" should {
    "compute the gradient of the squared error, as the finite differences do" in {
      val network = NeuralNetwork(List(3, 4, 2), Activation.sigmoid, new Random(1L))
      val x       = Vector(0.5, -1.0, 2.0)
      val y       = Vector(1.0, 0.0)
      val (gradient, _) = BackPropagation.gradients(network, x, y)
      def loss(n: NeuralNetwork): Double = BackPropagation.gradients(n, x, y)._2
      val h = 1e-6
      val agree = for {
        l <- network.layers.indices.toList
        j <- network.layers(l).weights.indices.toList
        i <- network.layers(l).weights(j).indices.toList
      } yield {
        def moved(d: Double): NeuralNetwork = {
          val layer = network.layers(l)
          val w     = layer.weights.updated(j, layer.weights(j).updated(i, layer.weights(j)(i) + d))
          NeuralNetwork(network.layers.updated(l, layer.copy(weights = w)))
        }
        math.abs((loss(moved(h)) - loss(moved(-h))) / (2 * h) - gradient(l)(j)(i)) < 1e-6
      }
      agree.forall(identity) must beTrue
    }
    "learn the irises with a hidden layer of 5 units, as aima-python's neural network learner" in {
      val h = BackPropLearning.neuralNetLearner(Iris.examples, List(5), 0.15, 75, new Random(1L))
      (accuracy(h, tests) must beGreaterThanOrEqualTo(1.0 / 3)) and
        (1.0 - accuracy(h, Iris.examples) must beLessThan(0.21))
    }
    "learn the irises with a perceptron network, as aima-python's perceptron learner" in {
      val h = BackPropLearning.perceptronLearner(Iris.examples, 0.01, 100, new Random(3L))
      (accuracy(h, tests) must beGreaterThan(0.5)) and (1.0 - accuracy(h, Iris.examples) must beLessThan(0.4))
    }
  }

  "The optimizers" should {
    "learn the irises by stochastic gradient descent with a hidden layer of 4 units" in {
      val start   = NeuralNetwork(List(4, 4, 3), Activation.sigmoid, new Random(1L))
      val trained = Optimizers.sgd(start, encoded, 0.15, 100, 1, new Random(11L))
      (accuracy(classifier(trained), tests) must beGreaterThan(0.7)) and
        (1.0 - accuracy(classifier(trained), Iris.examples) must beLessThan(0.15))
    }
    "learn the irises with Adam" in {
      val start   = NeuralNetwork(List(4, 4, 3), Activation.sigmoid, new Random(1L))
      val trained = Optimizers.adam(start, encoded, 0.01, 100, 1, new Random(11L))
      (accuracy(classifier(trained), tests) must beGreaterThan(0.7)) and
        (1.0 - accuracy(classifier(trained), Iris.examples) must beLessThan(0.15))
    }
  }

  "The activations" should {
    "have the derivatives of the finite differences" in {
      val activations = List(
        Activation.sigmoid,
        Activation.tanh,
        Activation.relu,
        Activation.elu(),
        Activation.leakyRelu(),
        Activation.softPlus,
        Activation.linear
      )
      val h = 1e-6
      activations.forall { g =>
        List(-1.5, -0.3, 0.4, 2.0).forall { in =>
          math.abs((g(in + h) - g(in - h)) / (2 * h) - g.derivative(in, g(in))) < 1e-5
        }
      } must beTrue
    }
    "make the softmax a distribution that keeps the order of its inputs" in {
      val p = Activation.softmax(Vector(1.0, 2.0, 3.0))
      (p.sum must beCloseTo(1.0, 1e-12)) and (p(2) must beCloseTo(math.exp(2.0) / (1.0 + math.exp(1.0) + math.exp(2.0)), 1e-12))
    }
  }

  "The one-dimensional layers" should {
    "convolve as equation 21.8, the kernel not flipped and the input padded with zeros" in {
      (Layers1D.convolve(Vector(1.0, 2.0, 3.0, 4.0), Vector(0.0, 1.0, 0.5)) must_== Vector(2.0, 3.5, 5.0, 4.0)) and
        (Layers1D.convolve(Vector(1.0, 2.0, 3.0, 4.0), Vector(1.0, 0.0, -1.0)) must_== Vector(-2.0, -2.0, -2.0, 3.0))
    }
    "cover one element more to the right of x_i with an even kernel" in {
      (Layers1D.convolve(Vector(1.0, 2.0, 3.0, 4.0, 5.0), Vector(1.0, 2.0)) must_==
        Vector(5.0, 8.0, 11.0, 14.0, 5.0)) and
        (Layers1D.convolve(Vector(1.0, 2.0, 3.0, 4.0), Vector(1.0, -1.0)) must_== Vector(-1.0, -1.0, -1.0, 4.0))
    }
    "pool the maximum of each window" in {
      Layers1D.maxPooling(Vector(1.0, 3.0, 2.0, 5.0, 4.0), 3) must_== Vector(3.0, 5.0, 5.0)
    }
    "normalize a batch to mean 0" in {
      val normalized = Layers1D.batchNormalization(Vector(1.0, 2.0, 3.0, 4.0), 1.0, 0.0)
      (normalized.sum must beCloseTo(0.0, 1e-12)) and (normalized(0) must beCloseTo(-1.1615465921385053, 1e-9))
    }
    "make a Gaussian kernel symmetric around its center" in {
      val k = Layers1D.gaussianKernel(5, 1.0)
      (k(0) must beCloseTo(k(4), 1e-15)) and (k(2) must beCloseTo(1.0 / math.sqrt(2.0 * math.Pi), 1e-12))
    }
  }
}
