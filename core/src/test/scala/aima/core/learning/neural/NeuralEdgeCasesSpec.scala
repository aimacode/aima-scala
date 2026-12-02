package aima.core.learning.neural

import org.specs2.mutable.Specification

import scala.util.Random

/** The edge cases of the neural networks: no layers, weights of 0, a single example, no epochs, kernels and windows
  * of one element, a constant input, a kernel longer than the input, and the empty sequence.
  *
  * @author Donato Meoli
  */
class NeuralEdgeCasesSpec extends Specification {

  // one example of two inputs and one output, and a network of two inputs, two hidden units and one output
  val x: Vector[Double]                                = Vector(0.5, -1.0)
  val y: Vector[Double]                                = Vector(1.0)
  val single: List[(Vector[Double], Vector[Double])]   = List((x, y))
  def network(seed: Long): NeuralNetwork               = NeuralNetwork(List(2, 2, 1), Activation.sigmoid, new Random(seed))
  def loss(net: NeuralNetwork): Double                 = BackPropagation.gradients(net, x, y)._2

  "A dense network" should {
    "be the identity without layers" in {
      NeuralNetwork(Nil).predict(Vector(1.0, 2.0)) must_== Vector(1.0, 2.0)
    }
    "give every sigmoid unit 0.5 with weights of 0" in {
      val zero = NeuralNetwork(List(DenseLayer(Vector.fill(3, 3)(0.0), Activation.sigmoid)))
      zero.predict(Vector(4.0, -7.0)) must_== Vector(0.5, 0.5, 0.5)
    }
  }

  "The training of a network" should {
    "leave the weights as they are after 0 epochs, with every optimizer" in {
      val net = network(1L)
      (BackPropLearning(single, net, 0.5, 0) must_== net) and
        (Optimizers.sgd(net, single, 0.5, 0, 1, new Random(2L)) must_== net) and
        (Optimizers.adam(net, single, 0.01, 0, 1, new Random(3L)) must_== net)
    }
    "reduce the loss of a single example, with every optimizer" in {
      val net = network(4L)
      (loss(BackPropLearning(single, net, 0.5, 50)) must beLessThan(loss(net))) and
        (loss(Optimizers.sgd(net, single, 0.5, 50, 1, new Random(5L))) must beLessThan(loss(net))) and
        (loss(Optimizers.adam(net, single, 0.05, 50, 1, new Random(6L))) must beLessThan(loss(net)))
    }
  }

  "The layers of a convolutional network" should {
    val input = Vector(1.0, 3.0, 2.0)
    "scale the input by a kernel of one element, and keep it with a window of one element" in {
      (Layers1D.convolve(input, Vector(2.0)) must_== Vector(2.0, 6.0, 4.0)) and (Layers1D.maxPooling(input, 1) must_== input)
    }
    "normalize a constant input to the shift beta" in {
      Layers1D.batchNormalization(Vector.fill(4)(5.0), 2.0, 0.5) must_== Vector.fill(4)(0.5)
    }
    "keep the size of the input with a kernel longer than the input" in {
      // equation 21.8 with zero padding: the convolution keeps the size of x, with 0 outside it
      (Layers1D.convolve(Vector(1.0), Vector(1.0, 1.0, 1.0)) must_== Vector(1.0)) and
        (Layers1D.convolve(Vector(1.0, 2.0, 3.0), Vector(1.0, 2.0, 3.0, 4.0, 5.0)) must_== Vector(26.0, 20.0, 14.0))
    }
  }

  "A recurrent network" should {
    val rnn = RecurrentNeuralNetwork.initial(2, 3, new Random(7L))
    "output sigmoid(b) = 0.5 on the empty sequence before training" in {
      (rnn.hiddenStates(Nil) must_== List(Vector.fill(3)(0.0))) and (rnn.predict(Nil) must_== 0.5)
    }
    "reduce the loss of a sequence of one element" in {
      val sequence = List(Vector(1.0, 0.0))
      val trained  = RecurrentNeuralNetwork.train(List((sequence, 1.0)), 3, 50, 0.5, new Random(7L))
      (trained.hiddenStates(sequence).size must_== 2) and (trained.loss(sequence, 1.0) must beLessThan(rnn.loss(sequence, 1.0)))
    }
  }

  "An autoencoder" should {
    val example = Vector(0.5, -0.5, 1.0)
    "be its initial autoencoder after 0 epochs" in {
      Autoencoder.train(List(example), 2, 0, 0.1, new Random(8L)) must_== Autoencoder.initial(3, 2, new Random(8L))
    }
    "reduce the reconstruction loss of a single example" in {
      Autoencoder.train(List(example), 2, 100, 0.1, new Random(9L)).loss(example) must
        beLessThan(Autoencoder.initial(3, 2, new Random(9L)).loss(example))
    }
  }
}
