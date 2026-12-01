package aima.core.learning.neural

import aima.core.probability.temporal.Matrix

import scala.util.Random

/** An autoencoder (section 21.7.1 of the 4th edition): an encoder z = tanh(W<sub>1</sub> x + b<sub>1</sub>) into
  * fewer hidden units than inputs, and a linear decoder x&#770; = W<sub>2</sub> z + b<sub>2</sub>, trained to
  * reconstruct its input, so that z is a compressed representation of x. It stands in for `AutoencoderLearner` of
  * aima-python, which builds the same network with Keras; here the gradient of the loss &frac12;
  * |x&#770; &minus; x|<sup>2</sup> is computed by hand with back-propagation.
  *
  * @author Donato Meoli
  */
final case class Autoencoder(
    w1: Vector[Vector[Double]],
    b1: Vector[Double],
    w2: Vector[Vector[Double]],
    b2: Vector[Double]
) {

  def encode(x: Vector[Double]): Vector[Double] = Matrix.times(w1, x).zip(b1).map { case (a, b) => math.tanh(a + b) }

  def decode(z: Vector[Double]): Vector[Double] = Matrix.times(w2, z).zip(b2).map { case (a, b) => a + b }

  def reconstruct(x: Vector[Double]): Vector[Double] = decode(encode(x))

  /** The loss &frac12; |x&#770; &minus; x|<sup>2</sup> of the reconstruction of x. */
  def loss(x: Vector[Double]): Double = 0.5 * reconstruct(x).zip(x).map { case (r, xi) => (r - xi) * (r - xi) }.sum

  /** The gradient of the loss of x with respect to every weight, as an autoencoder of the same shape. */
  def gradient(x: Vector[Double]): Autoencoder = {
    val z     = encode(x)
    val delta = decode(z).zip(x).map { case (r, xi) => r - xi }
    val dz    = Matrix.times(w2.transpose, delta).zip(z).map { case (d, zj) => d * (1.0 - zj * zj) }
    Autoencoder(
      dz.map(d => x.map(_ * d)),
      dz,
      delta.map(d => z.map(_ * d)),
      delta
    )
  }

  /** All the weights in one vector, in the order w1, b1, w2, b2. */
  def parameters: Vector[Double] = w1.flatten ++ b1 ++ w2.flatten ++ b2

  /** The autoencoder of the same shape with the given weights, in the order of [[parameters]]. */
  def withParameters(p: Vector[Double]): Autoencoder = {
    val k = b1.size
    val n = b2.size
    Autoencoder(
      p.slice(0, k * n).grouped(n).toVector,
      p.slice(k * n, k * n + k),
      p.slice(k * n + k, 2 * k * n + k).grouped(k).toVector,
      p.slice(2 * k * n + k, 2 * k * n + k + n)
    )
  }

  /** A step of gradient descent with the learning rate on the example x. */
  def update(x: Vector[Double], learningRate: Double): Autoencoder =
    withParameters(parameters.zip(gradient(x).parameters).map { case (w, g) => w - learningRate * g })
}

object Autoencoder {

  /** An autoencoder of the given numbers of inputs and hidden units, the weights drawn uniformly from [&minus;0.5,
    * 0.5] and the biases 0.
    */
  def initial(inputs: Int, hidden: Int, random: Random): Autoencoder = {
    def weight(): Double = random.nextDouble() - 0.5
    Autoencoder(
      Vector.fill(hidden, inputs)(weight()),
      Vector.fill(hidden)(0.0),
      Vector.fill(inputs, hidden)(weight()),
      Vector.fill(inputs)(0.0)
    )
  }

  /** An autoencoder trained by stochastic gradient descent, an example at a time in the order of the list, for the
    * given number of epochs.
    */
  def train(
      examples: List[Vector[Double]],
      hidden: Int,
      epochs: Int,
      learningRate: Double,
      random: Random
  ): Autoencoder = {
    val inputs = examples.headOption.fold(0)(_.size)
    (1 to epochs).foldLeft(initial(inputs, hidden, random)) { (autoencoder, _) =>
      examples.foldLeft(autoencoder)((current, x) => current.update(x, learningRate))
    }
  }
}
