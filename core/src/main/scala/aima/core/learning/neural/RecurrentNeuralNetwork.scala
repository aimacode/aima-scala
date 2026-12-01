package aima.core.learning.neural

import aima.core.probability.temporal.Matrix

import scala.util.Random

/** A simple recurrent neural network (section 21.6 of the 4th edition, figure 21.8): a layer of tanh hidden units
  * z<sub>t</sub> = tanh(W<sub>x,z</sub> x<sub>t</sub> + W<sub>z,z</sub> z<sub>t&minus;1</sub> + b<sub>z</sub>) fed
  * back to itself, from z<sub>0</sub> = 0, and a sigmoid output y = &sigma;(w<sub>z,y</sub> &middot;
  * z<sub>T</sub> + b<sub>y</sub>) read after the last input of the sequence, e.g., the probability that a sequence
  * belongs to a class. It stands in for `SimpleRNNLearner` of aima-python, which trains a Keras network on movie
  * reviews; here the gradient of the cross-entropy loss is computed by hand with back-propagation through time.
  *
  * @author Donato Meoli
  */
final case class RecurrentNeuralNetwork(
    wxz: Vector[Vector[Double]],
    wzz: Vector[Vector[Double]],
    bz: Vector[Double],
    wzy: Vector[Double],
    by: Double
) {

  /** The hidden states z<sub>0</sub> = 0, z<sub>1</sub>, ..., z<sub>T</sub> for the inputs x<sub>1</sub>, ...,
    * x<sub>T</sub>.
    */
  def hiddenStates(xs: List[Vector[Double]]): List[Vector[Double]] =
    xs.scanLeft(Vector.fill(bz.size)(0.0)) { (z, x) =>
      Matrix.times(wxz, x).zip(Matrix.times(wzz, z)).zip(bz).map { case ((a, r), b) => math.tanh(a + r + b) }
    }

  /** The output y for the sequence of inputs. */
  def predict(xs: List[Vector[Double]]): Double =
    RecurrentNeuralNetwork.sigmoid(Matrix.dot(wzy, hiddenStates(xs).last) + by)

  /** The cross-entropy loss &minus;t log y &minus; (1 &minus; t) log(1 &minus; y) of the output for the target t. */
  def loss(xs: List[Vector[Double]], t: Double): Double = {
    val y = predict(xs)
    -t * math.log(y) - (1.0 - t) * math.log(1.0 - y)
  }

  /** The gradient of the loss with respect to every weight, as a network of the same shape, by back-propagation
    * through time: the error y &minus; t at the output is propagated back to z<sub>T</sub> and from each
    * z<sub>t</sub> to z<sub>t&minus;1</sub> through the recurrent weights, the gradients of the shared weights being
    * summed over the time steps.
    */
  def gradient(xs: List[Vector[Double]], t: Double): RecurrentNeuralNetwork = {
    val zs    = hiddenStates(xs).toVector
    val delta = RecurrentNeuralNetwork.sigmoid(Matrix.dot(wzy, zs.last) + by) - t
    val h     = bz.size
    val n     = wxz.headOption.fold(0)(_.size)

    val zero = RecurrentNeuralNetwork(
      Vector.fill(h, n)(0.0),
      Vector.fill(h, h)(0.0),
      Vector.fill(h)(0.0),
      zs.last.map(_ * delta),
      delta
    )
    val (grad, _) = xs.toVector.indices.reverse.foldLeft((zero, wzy.map(_ * delta))) {
      case ((g, dz), step) =>
        // step is the index of the input x(step + 1), whose hidden state is zs(step + 1)
        val da = dz.zip(zs(step + 1)).map { case (d, z) => d * (1.0 - z * z) }
        val x  = xs(step)
        val next = g.copy(
          wxz = g.wxz.zip(da).map { case (row, d) => row.zip(x).map { case (w, xi) => w + d * xi } },
          wzz = g.wzz.zip(da).map { case (row, d) => row.zip(zs(step)).map { case (w, zi) => w + d * zi } },
          bz = g.bz.zip(da).map { case (b, d) => b + d }
        )
        (next, Matrix.times(wzz.transpose, da))
    }
    grad
  }

  /** All the weights in one vector, in the order wxz, wzz, bz, wzy, by. */
  def parameters: Vector[Double] = wxz.flatten ++ wzz.flatten ++ bz ++ wzy :+ by

  /** The network of the same shape with the given weights, in the order of [[parameters]]. */
  def withParameters(p: Vector[Double]): RecurrentNeuralNetwork = {
    val h = bz.size
    val n = wxz.headOption.fold(0)(_.size)
    RecurrentNeuralNetwork(
      p.slice(0, h * n).grouped(n).toVector,
      p.slice(h * n, h * n + h * h).grouped(h).toVector,
      p.slice(h * n + h * h, h * n + h * h + h),
      p.slice(h * n + h * h + h, h * n + h * h + 2 * h),
      p(h * n + h * h + 2 * h)
    )
  }

  /** A step of gradient descent with the learning rate on the example (xs, t). */
  def update(xs: List[Vector[Double]], t: Double, learningRate: Double): RecurrentNeuralNetwork =
    withParameters(parameters.zip(gradient(xs, t).parameters).map { case (w, g) => w - learningRate * g })
}

object RecurrentNeuralNetwork {

  def sigmoid(in: Double): Double = 1.0 / (1.0 + math.exp(-in))

  /** A network with the given numbers of inputs and hidden units, the weights drawn uniformly from [&minus;0.5, 0.5]
    * and the biases 0.
    */
  def initial(inputs: Int, hidden: Int, random: Random): RecurrentNeuralNetwork = {
    def weight(): Double = random.nextDouble() - 0.5
    RecurrentNeuralNetwork(
      Vector.fill(hidden, inputs)(weight()),
      Vector.fill(hidden, hidden)(weight()),
      Vector.fill(hidden)(0.0),
      Vector.fill(hidden)(weight()),
      0.0
    )
  }

  /** A network trained by stochastic gradient descent, an example at a time in the order of the list, for the given
    * number of epochs; each example is a sequence of inputs and its target 0 or 1.
    */
  def train(
      examples: List[(List[Vector[Double]], Double)],
      hidden: Int,
      epochs: Int,
      learningRate: Double,
      random: Random
  ): RecurrentNeuralNetwork = {
    val inputs = examples.headOption.flatMap(_._1.headOption).fold(0)(_.size)
    (1 to epochs).foldLeft(initial(inputs, hidden, random)) { (network, _) =>
      examples.foldLeft(network) { case (current, (xs, t)) => current.update(xs, t, learningRate) }
    }
  }
}
