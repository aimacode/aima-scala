package aima.core.perception

import scala.math.Ordering.Double.TotalOrdering

/** Edge detection and the histogram of oriented gradients (sections 24.2.1 and 24.3 of the 3rd edition; 25.2.1
  * and 25.3 in the 4th edition), after `array_normalization`, `gradient_edge_detector`,
  * `gaussian_derivative_edge_detector`, `laplacian_edge_detector` and `hog` of aima-python.
  *
  * @author Donato Meoli
  */
object EdgeDetection {

  /** The values shifted and scaled linearly so that their minimum is rangeMin and their maximum rangeMax; constant
    * values, which have no range to scale, all become rangeMin (the scale would be 0 / 0).
    */
  def arrayNormalization(values: Vector[Double], rangeMin: Double, rangeMax: Double): Vector[Double] = {
    val low     = values.min
    val shifted = values.map(_ - low)
    val high    = shifted.max
    if (high == 0.0) shifted.map(_ => rangeMin) else shifted.map(v => v * (rangeMax - rangeMin) / high + rangeMin)
  }

  /** The image normalized as a whole by [[arrayNormalization]]. */
  def normalizeImage(image: Image, rangeMin: Double, rangeMax: Double): Image = {
    val width = image.head.size
    arrayNormalization(image.flatten, rangeMin, rangeMax).grouped(width).toVector
  }

  /** The convolution of equation (21.8) along both dimensions, of the size of the image, the pixels outside the
    * image taken as 0: out(i)(j) = &sum;<sub>a,b</sub> k(a)(b) image(i + a &minus; o<sub>y</sub>)(j + b &minus;
    * o<sub>x</sub>), with o<sub>y</sub> and o<sub>x</sub> the integer halves of the kernel height and width minus 1.
    * As in [[aima.core.learning.neural.Layers1D.convolve]], the kernel is not flipped, and the extra element of an
    * even side of the kernel lies below and to the right.
    */
  def convolve2D(image: Image, kernel: Image): Image = {
    val (height, width) = (image.size, image.head.size)
    val oy              = (kernel.size - 1) / 2
    val ox              = (kernel.head.size - 1) / 2
    Vector.tabulate(height, width) { (i, j) =>
      (for {
        a <- kernel.indices
        b <- kernel(a).indices
        y = i + a - oy
        x = j + b - ox
        if y >= 0 && y < height && x >= 0 && x < width
      } yield kernel(a)(b) * image(y)(x)).sum
    }
  }

  /** The size &times; size Gaussian kernel of standard deviation sigma centered in the middle, normalized to sum to 1
    * (`gaussian_kernel_2D` of aima-python).
    */
  def gaussianKernel2D(size: Int = 3, sigma: Double = 0.5): Image = {
    // the offsets from the center, as numpy's mgrid[-size // 2 + 1 : size // 2 + 1]
    val start = 1 - (size + 1) / 2
    val g = Vector.tabulate(size, size) { (i, j) =>
      val (x, y) = ((start + i).toDouble, (start + j).toDouble)
      math.exp(-(x * x + y * y) / (2.0 * sigma * sigma))
    }
    val total = g.flatten.sum
    g.map(_.map(_ / total))
  }

  private val xFilter: Image = Vector(Vector(1.0, -1.0))
  private val yFilter: Image = Vector(Vector(1.0), Vector(-1.0))

  private def add(a: Image, b: Image): Image = a.zip(b).map { case (u, v) => u.zip(v).map { case (x, y) => x + y } }

  /** The edges as the sum of the convolutions with the gradient filters [1, &minus;1] and its transpose,
    * normalized to [0, 255].
    */
  def gradientEdgeDetector(image: Image): Image =
    normalizeImage(add(convolve2D(image, xFilter), convolve2D(image, yFilter)), 0.0, 255.0)

  /** The edges by the convolutions with the derivatives of a Gaussian kernel, normalized to [0, 255]. */
  def gaussianDerivativeEdgeDetector(image: Image): Image = {
    val gaussian = gaussianKernel2D()
    normalizeImage(
      add(convolve2D(image, convolve2D(gaussian, xFilter)), convolve2D(image, convolve2D(gaussian, yFilter))),
      0.0,
      255.0
    )
  }

  /** The edges by the convolution with the Laplacian kernel, normalized to [0, 255]. */
  def laplacianEdgeDetector(image: Image): Image =
    normalizeImage(
      convolve2D(image, Vector(Vector(0.0, -1.0, 0.0), Vector(-1.0, 4.0, -1.0), Vector(0.0, -1.0, 0.0))),
      0.0,
      255.0
    )

  /** The derivatives of the image along the rows (y) and the columns (x), by central differences inside and by
    * one-sided differences on the border (numpy's gradient).
    */
  def gradient(image: Image): (Image, Image) = {
    def derivative(v: Vector[Double]): Vector[Double] =
      if (v.size < 2) v.map(_ => 0.0)
      else
        Vector.tabulate(v.size) { i =>
          if (i == 0) v(1) - v(0)
          else if (i == v.size - 1) v(i) - v(i - 1)
          else (v(i + 1) - v(i - 1)) / 2.0
        }
    (image.transpose.map(derivative).transpose, image.map(derivative))
  }

  /** The histogram of oriented gradients of Dalal and Triggs: for each cell of cellSize &times; cellSize pixels, the
    * histogram of the unsigned orientations (in [0, 180) degrees, in bins equal bins) of the gradients weighted by
    * their magnitudes; the histograms of each block of blockSize &times; blockSize cells are concatenated and
    * normalized to unit L2 norm, and the blocks concatenated (the histograms themselves if there is no block).
    */
  def hog(image: Image, cellSize: Int = 8, bins: Int = 9, blockSize: Int = 2): Vector[Double] = {
    val (gy, gx)   = gradient(image)
    val cellsY     = image.size / cellSize
    val cellsX     = image.head.size / cellSize
    val binWidth   = 180.0 / bins
    val histograms = Vector.tabulate(cellsY, cellsX) { (cy, cx) =>
      val pixels = for {
        r <- cy * cellSize until (cy + 1) * cellSize
        c <- cx * cellSize until (cx + 1) * cellSize
      } yield {
        val degrees     = math.toDegrees(math.atan2(gy(r)(c), gx(r)(c)))
        val orientation = ((degrees % 180.0) + 180.0) % 180.0
        (math.floor(orientation / binWidth).toInt % bins, math.hypot(gx(r)(c), gy(r)(c)))
      }
      Vector.tabulate(bins)(k => pixels.collect { case (b, m) if b == k => m }.sum)
    }
    val epsilon = 1e-5
    val blocks = for {
      by <- 0 to cellsY - blockSize
      bx <- 0 to cellsX - blockSize
    } yield {
      val block = (by until by + blockSize).flatMap(y => (bx until bx + blockSize).flatMap(x => histograms(y)(x)))
      val norm  = math.sqrt(block.map(v => v * v).sum + epsilon * epsilon)
      block.map(_ / norm).toVector
    }
    if (blocks.isEmpty) histograms.flatten.flatten else blocks.toVector.flatten
  }
}
