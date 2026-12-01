package aima.core.learning.neural

import scala.util.Random

/** An activation function g of the units of a neural network, with its derivative g&prime;(in) written in terms of
  * the input in and of the output g(in), whichever is cheaper.
  *
  * Section 18.7.1 (3rd edition; 21.1 in the 4th edition), after the activations of aima-python's learning.py and
  * deep_learning.py.
  *
  * @author Donato Meoli
  */
final case class Activation(name: String, g: Double => Double, derivative: (Double, Double) => Double) {
  def apply(in: Double): Double = g(in)
}

object Activation {

  val sigmoid: Activation = Activation("sigmoid", in => 1.0 / (1.0 + math.exp(-in)), (_, out) => out * (1.0 - out))

  val relu: Activation = Activation("relu", in => math.max(0.0, in), (in, _) => if (in > 0.0) 1.0 else 0.0)

  def elu(alpha: Double = 0.01): Activation =
    Activation(
      "elu",
      in => if (in > 0.0) in else alpha * (math.exp(in) - 1.0),
      (in, out) => if (in > 0.0) 1.0 else out + alpha
    )

  def leakyRelu(alpha: Double = 0.01): Activation =
    Activation("leaky relu", in => if (in > 0.0) in else alpha * in, (in, _) => if (in > 0.0) 1.0 else alpha)

  val tanh: Activation = Activation("tanh", in => math.tanh(in), (_, out) => 1.0 - out * out)

  val softPlus: Activation =
    Activation("softplus", in => math.log(1.0 + math.exp(in)), (in, _) => 1.0 / (1.0 + math.exp(-in)))

  val linear: Activation = Activation("linear", in => in, (_, _) => 1.0)

  /** The softmax of a vector, the distribution proportional to the exponentials of its elements. */
  def softmax(v: Vector[Double]): Vector[Double] = {
    val top   = v.foldLeft(Double.NegativeInfinity)(math.max)
    val exps  = v.map(x => math.exp(x - top))
    val total = exps.sum
    exps.map(_ / total)
  }
}

/** A fully connected layer: weights(j)(0) is the bias weight of unit j, the weight of the dummy input
  * a<sub>0</sub> = 1, and weights(j)(i) for i &ge; 1 the weight from the input i &minus; 1 to the unit j.
  */
final case class DenseLayer(weights: Vector[Vector[Double]], activation: Activation) {

  /** The weighted inputs in<sub>j</sub> = &sum;<sub>i</sub> w<sub>i,j</sub> a<sub>i</sub> of the units. */
  def inputs(a: Vector[Double]): Vector[Double] =
    weights.map(w => w.head + w.tail.zip(a).map { case (wi, ai) => wi * ai }.sum)

  def forward(a: Vector[Double]): Vector[Double] = inputs(a).map(activation(_))
}

/** A feed-forward network, a sequence of dense layers. */
final case class NeuralNetwork(layers: List[DenseLayer]) {

  def predict(x: Vector[Double]): Vector[Double] = layers.foldLeft(x)((a, layer) => layer.forward(a))

  /** The input of the network followed by the weighted inputs and the outputs of each layer. */
  def propagate(x: Vector[Double]): List[(Vector[Double], Vector[Double])] =
    layers
      .scanLeft((Vector.empty[Double], x)) {
        case ((_, a), layer) =>
          val in = layer.inputs(a)
          (in, in.map(layer.activation(_)))
      }
      .tail
}

object NeuralNetwork {

  /** A network with the given numbers of units per layer, the inputs first, and the same activation everywhere;
    * the weights are drawn uniformly in [&minus;0.5, 0.5], layer by layer and unit by unit, bias first.
    */
  def apply(sizes: List[Int], activation: Activation, random: Random): NeuralNetwork =
    NeuralNetwork(sizes.zip(sizes.tail).map {
      case (in, out) => DenseLayer(Vector.fill(out, in + 1)(random.nextDouble() - 0.5), activation)
    })
}

/** The gradient of the squared error loss L = &frac12; &sum;<sub>k</sub> (y<sub>k</sub> &minus;
  * a<sub>k</sub>)<sup>2</sup> of a network on one example with respect to its weights, by back-propagation, and the
  * loss itself.
  *
  * Section 18.7.4 (3rd edition; 21.4.1 in the 4th edition), after `BackPropagation` of aima-python's
  * deep_learning.py. The error of the output unit j is &Delta;[j] = g&prime;(in<sub>j</sub>)(y<sub>j</sub> &minus;
  * a<sub>j</sub>), that of a hidden unit i is &Delta;[i] = g&prime;(in<sub>i</sub>) &sum;<sub>j</sub>
  * w<sub>i,j</sub> &Delta;[j], and &part;L/&part;w<sub>i,j</sub> = &minus;a<sub>i</sub> &Delta;[j].
  */
object BackPropagation {

  /** The errors &Delta; of the units of each layer, from the first layer to the output layer. */
  def deltas(network: NeuralNetwork, x: Vector[Double], y: Vector[Double]): List[Vector[Double]] = {
    val propagated     = network.propagate(x)
    val (inL, outL)    = propagated.last
    val outputLayer    = network.layers.last
    val outputDelta    = Vector.tabulate(y.size)(j => outputLayer.activation.derivative(inL(j), outL(j)) * (y(j) - outL(j)))
    val hidden         = network.layers.zip(propagated).init
    val following      = network.layers.tail
    hidden.zip(following).foldRight(List(outputDelta)) {
      case (((layer, (in, out)), next), later) =>
        val nextDelta = later.head
        val delta = in.indices.toVector.map { i =>
          layer.activation.derivative(in(i), out(i)) * next.weights.indices.map(j => next.weights(j)(i + 1) * nextDelta(j)).sum
        }
        delta :: later
    }
  }

  /** The gradient &part;L/&part;w of each layer, indexed as its weights, and the loss on the example. */
  def gradients(network: NeuralNetwork, x: Vector[Double], y: Vector[Double]): (List[Vector[Vector[Double]]], Double) = {
    val propagated = network.propagate(x)
    val inputs     = x :: propagated.map(_._2).init
    val gradient = deltas(network, x, y).zip(inputs).map {
      case (delta, a) => delta.map(d => (1.0 +: a).map(ai => -ai * d))
    }
    val output = propagated.last._2
    (gradient, 0.5 * y.zip(output).map { case (t, o) => (t - o) * (t - o) }.sum)
  }
}
