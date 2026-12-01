package aima.core.learning.neural

import scala.math.Ordering.Double.TotalOrdering

/** The forward computations of the one-dimensional convolutional, pooling and batch normalization layers of
  * sections 21.3 and 21.4.2 of the 4th edition, after `ConvLayer1D`, `MaxPoolingLayer1D` and
  * `BatchNormalizationLayer` of aima-python's deep_learning.py (where they are not trained either).
  *
  * @author Donato Meoli
  */
object Layers1D {

  /** The kernel of the given size with the values of the Gaussian density of mean (size &minus; 1)/2 and the given
    * standard deviation at 0, ..., size &minus; 1.
    */
  def gaussianKernel(size: Int, deviation: Double = 0.1): Vector[Double] = {
    val mean = (size - 1) / 2.0
    Vector.tabulate(size) { i =>
      math.exp(-0.5 * ((i - mean) / deviation) * ((i - mean) / deviation)) / (math.sqrt(2.0 * math.Pi) * deviation)
    }
  }

  /** The convolution z<sub>i</sub> = &sum;<sub>j</sub> k<sub>j</sub> x<sub>i+j&minus;l</sub> of x with the kernel
    * k of size 2l + 1 (section 21.3), with the inputs outside x taken as 0, so that z has the size of x (the
    * convolution of numpy's mode "same"). The kernel is flipped as in the mathematical convolution.
    */
  def convolve(x: Vector[Double], kernel: Vector[Double]): Vector[Double] = {
    val offset = (kernel.size - 1) / 2
    Vector.tabulate(x.size) { i =>
      kernel.indices.map { j =>
        val index = i + offset - j
        if (index >= 0 && index < x.size) kernel(j) * x(index) else 0.0
      }.sum
    }
  }

  /** The maximum of each window of the given size of x (with stride 1 and no padding). */
  def maxPooling(x: Vector[Double], size: Int): Vector[Double] = x.sliding(size).map(_.max).toVector

  /** Batch normalization (section 21.4.2): each input normalized by the mean &mu; and the sample standard
    * deviation &sigma; of the batch, then scaled and shifted, &gamma; (x &minus; &mu;) / &radic;(&epsilon; +
    * &sigma;<sup>2</sup>) + &beta;.
    */
  def batchNormalization(x: Vector[Double], gamma: Double, beta: Double, epsilon: Double = 0.001): Vector[Double] = {
    val mean     = x.sum / x.size
    val variance = x.map(v => (v - mean) * (v - mean)).sum / (x.size - 1)
    x.map(v => gamma * (v - mean) / math.sqrt(epsilon + variance) + beta)
  }
}
