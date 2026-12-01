package aima.core.learning.neural

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
  * <pre>
  * function BACK-PROP-LEARNING(examples, network) returns a neural network
  *   inputs: examples, a set of examples, each with input vector x and output vector y
  *           network, a multilayer network with L layers, weights w<sub>i,j</sub>, activation function g
  *   local variables: &Delta;, a vector of errors, indexed by network node
  *
  *   repeat
  *     for each weight w<sub>i,j</sub> in network do
  *       w<sub>i,j</sub> &larr; a small random number
  *     for each example (x, y) in examples do
  *       // Propagate the inputs forward to compute the outputs
  *       for each node i in the input layer do
  *         a<sub>i</sub> &larr; x<sub>i</sub>
  *       for &ell; = 2 to L do
  *         for each node j in layer &ell; do
  *           in<sub>j</sub> &larr; &sum;<sub>i</sub> w<sub>i,j</sub> a<sub>i</sub>
  *           a<sub>j</sub> &larr; g(in<sub>j</sub>)
  *       // Propagate deltas backward from output layer to input layer
  *       for each node j in the output layer do
  *         &Delta;[j] &larr; g&prime;(in<sub>j</sub>) &times; (y<sub>j</sub> &minus; a<sub>j</sub>)
  *       for &ell; = L &minus; 1 to 1 do
  *         for each node i in layer &ell; do
  *           &Delta;[i] &larr; g&prime;(in<sub>i</sub>) &sum;<sub>j</sub> w<sub>i,j</sub> &Delta;[j]
  *       // Update every weight in network using deltas
  *       for each weight w<sub>i,j</sub> in network do
  *         w<sub>i,j</sub> &larr; w<sub>i,j</sub> + &alpha; &times; a<sub>i</sub> &times; &Delta;[j]
  *   until some stopping criterion is satisfied
  *   return network
  * </pre>
  *
  * Figure 18.24 (3rd edition; section 21.4.1 in the 4th edition).
  *
  * The weights are initialized once, when the network is built (the initialization inside the loop of the figure
  * would forget what each pass learned), and the stopping criterion is a number of epochs, i.e., of passes over the
  * examples in their order. After `BackPropagationLearner`, `NeuralNetLearner` and `PerceptronLearner` of
  * aima-python's learning.py; the units here have a bias weight, the weight of a dummy input fixed to 1.
  *
  * @author Donato Meoli
  */
object BackPropLearning {

  def apply(
      examples: List[(Vector[Double], Vector[Double])],
      network: NeuralNetwork,
      learningRate: Double,
      epochs: Int
  ): NeuralNetwork =
    (1 to epochs).foldLeft(network) { (net, _) =>
      examples.foldLeft(net) {
        case (current, (x, y)) => Optimizers.step(current, BackPropagation.gradients(current, x, y)._1, learningRate)
      }
    }

  /** The one-hot encoding of the index among n classes. */
  def oneHot(index: Int, n: Int): Vector[Double] = Vector.tabulate(n)(i => if (i == index) 1.0 else 0.0)

  /** A classifier learned by a network with the given hidden layers and an output unit for each class, trained by
    * back-propagation on the one-hot encodings of the classes; it predicts the class of the output unit with the
    * highest activation.
    */
  def neuralNetLearner[T](
      examples: List[(Vector[Double], T)],
      hiddenLayers: List[Int],
      learningRate: Double,
      epochs: Int,
      random: Random,
      activation: Activation = Activation.sigmoid
  ): Vector[Double] => T = {
    val classes = examples.map(_._2).distinct.toVector
    val sizes   = (examples.head._1.size :: hiddenLayers) :+ classes.size
    val encoded = examples.map { case (x, t) => (x, oneHot(classes.indexOf(t), classes.size)) }
    val network = apply(encoded, NeuralNetwork(sizes, activation, random), learningRate, epochs)
    x => {
      val output = network.predict(x)
      classes(output.indices.maxBy(output))
    }
  }

  /** The perceptron network: a single layer of sigmoid output units, one for each class, and no hidden layer. */
  def perceptronLearner[T](
      examples: List[(Vector[Double], T)],
      learningRate: Double,
      epochs: Int,
      random: Random
  ): Vector[Double] => T =
    neuralNetLearner(examples, Nil, learningRate, epochs, random)
}

/** The optimizers of the weights of a network on minibatches of examples: stochastic gradient descent and Adam
  * (section 21.4 of the 4th edition), after `stochastic_gradient_descent` and `adam` of aima-python's
  * deep_learning.py. The examples are shuffled at each epoch, and the gradient of a minibatch is the average of
  * those of its examples.
  */
object Optimizers {

  type Weights = List[Vector[Vector[Double]]]

  /** The network with each weight moved by &minus;&alpha; times its gradient. */
  def step(network: NeuralNetwork, gradient: Weights, learningRate: Double): NeuralNetwork =
    NeuralNetwork(network.layers.zip(gradient).map {
      case (layer, g) => layer.copy(weights = combine(layer.weights, g)((w, d) => w - learningRate * d))
    })

  /** The average gradient of the examples of a minibatch, and their total loss. */
  def batchGradient(network: NeuralNetwork, batch: List[(Vector[Double], Vector[Double])]): (Weights, Double) = {
    val all  = batch.map { case (x, y) => BackPropagation.gradients(network, x, y) }
    val sum  = all.map(_._1).reduce((a, b) => a.zip(b).map { case (u, v) => combine(u, v)(_ + _) })
    val size = batch.size.toDouble
    (sum.map(_.map(_.map(_ / size))), all.map(_._2).sum)
  }

  /** Stochastic gradient descent on minibatches of batchSize examples, for the given number of epochs. */
  def sgd(
      network: NeuralNetwork,
      examples: List[(Vector[Double], Vector[Double])],
      learningRate: Double,
      epochs: Int,
      batchSize: Int,
      random: Random
  ): NeuralNetwork =
    (1 to epochs).foldLeft(network) { (net, _) =>
      random.shuffle(examples).grouped(batchSize).foldLeft(net) { (current, batch) =>
        step(current, batchGradient(current, batch)._1, learningRate)
      }
    }

  /** Adam: with the gradient g of the minibatch at step t, the first and second moment estimates s &larr;
    * &rho;<sub>1</sub> s + (1 &minus; &rho;<sub>1</sub>) g and r &larr; &rho;<sub>2</sub> r + (1 &minus;
    * &rho;<sub>2</sub>) g<sup>2</sup>, corrected for their bias as &#348; = s / (1 &minus;
    * &rho;<sub>1</sub><sup>t</sup>) and r&#770; = r / (1 &minus; &rho;<sub>2</sub><sup>t</sup>), move each weight by
    * &minus;&alpha; &#348; / (&radic;r&#770; + &delta;).
    */
  def adam(
      network: NeuralNetwork,
      examples: List[(Vector[Double], Vector[Double])],
      learningRate: Double,
      epochs: Int,
      batchSize: Int,
      random: Random,
      rho1: Double = 0.9,
      rho2: Double = 0.999,
      delta: Double = 1e-8
  ): NeuralNetwork = {
    val zero: Weights = network.layers.map(_.weights.map(_.map(_ => 0.0)))
    val (trained, _, _, _) = (1 to epochs).foldLeft((network, zero, zero, 0)) {
      case (state, _) =>
        random.shuffle(examples).grouped(batchSize).foldLeft(state) {
          case ((current, s, r, t), batch) =>
            val g       = batchGradient(current, batch)._1
            val newT    = t + 1
            val newS    = zipWith(s, g)((si, gi) => rho1 * si + (1.0 - rho1) * gi)
            val newR    = zipWith(r, g)((ri, gi) => rho2 * ri + (1.0 - rho2) * gi * gi)
            val sCorr   = 1.0 - math.pow(rho1, newT.toDouble)
            val rCorr   = 1.0 - math.pow(rho2, newT.toDouble)
            val updates = zipWith(newS, newR)((si, ri) => (si / sCorr) / (math.sqrt(ri / rCorr) + delta))
            (step(current, updates, learningRate), newS, newR, newT)
        }
    }
    trained
  }

  private def combine(a: Vector[Vector[Double]], b: Vector[Vector[Double]])(f: (Double, Double) => Double)
      : Vector[Vector[Double]] =
    a.zip(b).map { case (u, v) => u.zip(v).map { case (x, y) => f(x, y) } }

  private def zipWith(a: Weights, b: Weights)(f: (Double, Double) => Double): Weights =
    a.zip(b).map { case (u, v) => combine(u, v)(f) }
}
