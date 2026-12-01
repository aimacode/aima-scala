package aima.core.learning.neural

import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * @author Donato Meoli
 */
class DeepLearningSpec extends Specification {

  // the largest difference between the gradient and the central differences of the loss, over all the weights
  def gradientError(parameters: Vector[Double], gradient: Vector[Double], loss: Vector[Double] => Double): Double = {
    val h = 1e-5
    parameters.indices.map { i =>
      val plus    = loss(parameters.updated(i, parameters(i) + h))
      val minus   = loss(parameters.updated(i, parameters(i) - h))
      math.abs((plus - minus) / (2.0 * h) - gradient(i))
    }.max
  }

  // the 16 sequences of 4 bits, each bit an input of size 1, with target their first bit: the network has to remember
  // it for three steps
  val firstBit: List[(List[Vector[Double]], Double)] = (0 until 16).toList.map { code =>
    val bits = (0 until 4).toList.map(i => ((code >> (3 - i)) & 1).toDouble)
    (bits.map(b => Vector(b)), bits.head)
  }

  "The recurrent neural network" should {
    "compute the gradient of back-propagation through time as the central differences of the loss" in {
      val network = RecurrentNeuralNetwork.initial(2, 3, new Random(1L))
      val xs      = List(Vector(1.0, 0.0), Vector(0.5, -1.0), Vector(-0.3, 0.8))
      val error =
        gradientError(network.parameters, network.gradient(xs, 1.0).parameters, p => network.withParameters(p).loss(xs, 1.0))
      error must beLessThan(1e-6)
    }
    "keep its weights through parameters and withParameters" in {
      val network = RecurrentNeuralNetwork.initial(2, 3, new Random(2L))
      network.withParameters(network.parameters) must_== network
    }
    "start from the hidden state 0 and keep a hidden state for each input" in {
      val network = RecurrentNeuralNetwork.initial(1, 4, new Random(3L))
      val states  = network.hiddenStates(firstBit.head._1)
      (states must haveSize(5)) and (states.head must_== Vector.fill(4)(0.0))
    }
    "learn to remember the first bit of a sequence of 4 bits" in {
      val network = RecurrentNeuralNetwork.train(firstBit, 4, 300, 0.1, new Random(4L))
      (firstBit.forall { case (xs, t) => (network.predict(xs) > 0.5) == (t > 0.5) } must beTrue) and
        (firstBit.map { case (xs, t) => network.loss(xs, t) }.sum / firstBit.size must beLessThan(0.1))
    }
  }

  // points on the line through the origin with direction (1, 2, 2) / 3, which one hidden unit can encode
  val line: List[Vector[Double]] =
    (-4 to 4).toList.map(i => Vector(1.0, 2.0, 2.0).map(_ * i / 12.0))

  def meanLoss(autoencoder: Autoencoder): Double = line.map(autoencoder.loss).sum / line.size

  "The autoencoder" should {
    "compute the gradient of back-propagation as the central differences of the loss" in {
      val autoencoder = Autoencoder.initial(3, 2, new Random(5L))
      val x           = Vector(0.4, -0.7, 1.1)
      gradientError(autoencoder.parameters, autoencoder.gradient(x).parameters, p => autoencoder.withParameters(p).loss(x)) must
        beLessThan(1e-6)
    }
    "keep its weights through parameters and withParameters" in {
      val autoencoder = Autoencoder.initial(3, 2, new Random(6L))
      autoencoder.withParameters(autoencoder.parameters) must_== autoencoder
    }
    "compress points on a line into one hidden unit, reconstructing them within 1% of their spread" in {
      val autoencoder = Autoencoder.train(line, 1, 500, 0.1, new Random(7L))
      val spread      = line.map(x => 0.5 * x.map(v => v * v).sum).sum / line.size
      (autoencoder.encode(line.head) must haveSize(1)) and (meanLoss(autoencoder) must beLessThan(0.01 * spread))
    }
  }
}
