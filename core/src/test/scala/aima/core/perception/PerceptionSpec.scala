package aima.core.perception

import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * @author Donato Meoli
 */
class PerceptionSpec extends Specification {

  def close(a: Image, b: Image, tolerance: Double): Boolean =
    a.size == b.size && a.zip(b).forall {
      case (u, v) => u.size == v.size && u.zip(v).forall { case (x, y) => math.abs(x - y) <= tolerance }
    }

  // the 3 x 3 picture with 3 gray levels of aima-python's tests
  val grayScaleImage: Image = Segmentation.genGrayScalePicture(3)

  "The array normalization" should {
    "map [1, 2, 3, 4, 5] onto [0, 1] and onto [1, 2]" in {
      (EdgeDetection.arrayNormalization(Vector(1.0, 2.0, 3.0, 4.0, 5.0), 0.0, 1.0) must_==
        Vector(0.0, 0.25, 0.5, 0.75, 1.0)) and
        (EdgeDetection.arrayNormalization(Vector(1.0, 2.0, 3.0, 4.0, 5.0), 1.0, 2.0) must_==
          Vector(1.0, 1.25, 1.5, 1.75, 2.0))
    }
  }

  "The convolution" should {
    "convolve as equation 21.8 along both dimensions, the kernel not flipped" in {
      val image = Vector(Vector(1.0, 2.0, 3.0), Vector(4.0, 5.0, 6.0))
      (EdgeDetection.convolve2D(image, Vector(Vector(1.0, -1.0))) must_==
        Vector(Vector(-1.0, -1.0, 3.0), Vector(-1.0, -1.0, 6.0))) and
        (EdgeDetection.convolve2D(image, Vector(Vector(1.0), Vector(-1.0))) must_==
          Vector(Vector(-3.0, -3.0, -3.0), Vector(4.0, 5.0, 6.0))) and
        (EdgeDetection.convolve2D(Vector(Vector(1.0, 2.0)), Vector.fill(3, 3)(1.0)) must_== Vector(Vector(3.0, 3.0)))
    }
    "use the normalized 3 x 3 Gaussian kernel of standard deviation 0.5" in {
      val k = EdgeDetection.gaussianKernel2D()
      (k(1)(1) must beCloseTo(0.6193470305571772, 1e-12)) and (k(0)(1) must beCloseTo(0.0838195058022106, 1e-12)) and
        (k(0)(0) must beCloseTo(0.011343736558495071, 1e-12))
    }
  }

  "The edge detectors" should {
    val image = Segmentation.genGrayScalePicture(4, 2)

    "find the edges of a gray square with the gradient filters" in {
      close(
        EdgeDetection.gradientEdgeDetector(image),
        Vector(
          Vector(127.5, 63.75, 127.5, 191.25),
          Vector(63.75, 0.0, 127.5, 191.25),
          Vector(127.5, 127.5, 127.5, 191.25),
          Vector(191.25, 191.25, 191.25, 255.0)
        ),
        1e-9
      ) must beTrue
    }
    "find the edges of a gray square with the Laplacian filter" in {
      close(
        EdgeDetection.laplacianEdgeDetector(image),
        Vector(
          Vector(127.5, 63.75, 255.0, 255.0),
          Vector(63.75, 0.0, 191.25, 191.25),
          Vector(255.0, 191.25, 127.5, 191.25),
          Vector(255.0, 191.25, 191.25, 255.0)
        ),
        1e-9
      ) must beTrue
    }
    "find the edges of a gray square with the derivatives of a Gaussian" in {
      close(
        EdgeDetection.gaussianDerivativeEdgeDetector(image),
        Vector(
          Vector(0.0, 32.453621, 255.0, 127.5),
          Vector(32.453621, 38.624249, 148.869001, 17.255249),
          Vector(255.0, 148.869001, 64.907242, 17.255249),
          Vector(127.5, 17.255249, 17.255249, 0.0)
        ),
        1e-5
      ) must beTrue
    }
  }

  "The histogram of oriented gradients" should {
    "give one normalized block of 2 x 2 cells of 9 bins for a vertical edge" in {
      val image    = Vector.tabulate(16, 16)((_, j) => if (j >= 8) 255.0 else 0.0)
      val features = EdgeDetection.hog(image, cellSize = 8, bins = 9, blockSize = 2)
      val expected = Vector.tabulate(36)(i => if (i % 9 == 0) 0.5 else 0.0)
      (features.size must_== 36) and (math.sqrt(features.map(f => f * f).sum) must beCloseTo(1.0, 1e-3)) and
        (features.zip(expected).forall { case (f, e) => math.abs(f - e) < 1e-6 } must beTrue)
    }
  }

  "The sum of squared differences" should {
    val a = Vector.tabulate(6, 6)((i, j) => math.pow((6 * i + j).toDouble, 1.5))
    val b = OpticalFlow.roll(a, 2, -1)

    "be 0 with no shift between a frame and itself" in {
      OpticalFlow.sumSquaredDifference(a, a, 2) must_== (((0, 0), 0.0))
    }
    "find the shift that brings the second frame back onto the first" in {
      val ((dy, dx), ssd) = OpticalFlow.sumSquaredDifference(a, b, 2)
      ((dy, dx) must_== ((-2, 1))) and (ssd must beCloseTo(0.0, 1e-9))
    }
    "be large between different frames" in {
      OpticalFlow.sumSquaredDifference(a, a.map(_.map(_ + 100.0)), 1)._2 must beCloseTo(360000.0, 1e-6)
    }
  }

  "The gray-scale pictures" should {
    "have 3 levels in a 3 x 3 picture and 2 levels in a 2 x 2 picture" in {
      (grayScaleImage must_== Vector(Vector(0.0, 125.0, 250.0), Vector(125.0, 125.0, 250.0), Vector(250.0, 250.0, 250.0))) and
        (Segmentation.genGrayScalePicture(2, 2) must_== Vector(Vector(0.0, 250.0), Vector(250.0, 250.0)))
    }
  }

  "The graph of an image" should {
    "weigh the edges as 255 minus the difference of the pixels" in {
      (Segmentation.generateEdgeWeight(grayScaleImage, (0, 0), (2, 2)) must_== 5.0) and
        (Segmentation.generateEdgeWeight(grayScaleImage, (1, 0), (0, 1)) must_== 255.0)
    }
    "be searched breadth first along the edges of positive flow" in {
      val graph             = ImageGraph(grayScaleImage)
      val (reached, parent) = graph.bfs((0, 0), (2, 2))
      (graph.bfs((1, 1), (0, 0))._1 must beFalse) and (reached must beTrue) and (parent must haveSize(8))
    }
    "be cut in 4 edges in the 3 x 3 picture and in 10 edges in the 10 x 10 picture" in {
      (ImageGraph(Segmentation.genGrayScalePicture(3, 2)).minCut((0, 0), (2, 2)) must haveSize(4)) and
        (ImageGraph(Segmentation.genGrayScalePicture(10, 2)).minCut((0, 0), (9, 9)) must haveSize(10))
    }
  }

  "The half discs" should {
    "come in 8 halves at each scale" in {
      val discs = Segmentation.genDiscs(100, 2)
      (discs must haveSize(2)) and (discs(0) must haveSize(8)) and (discs(1) must haveSize(8))
    }
    "split the disc of size 3 into its lower and upper halves" in {
      val discs = Segmentation.genDiscs(3).head
      (discs(0) must_== Vector(Vector(0.0, 0.0, 0.0), Vector(255.0, 255.0, 255.0), Vector(0.0, 255.0, 0.0))) and
        (discs(1) must_== Vector(Vector(0.0, 255.0, 0.0), Vector(255.0, 255.0, 255.0), Vector(0.0, 0.0, 0.0))) and
        (discs(4) must_== Vector(Vector(0.0, 0.0, 0.0), Vector(255.0, 255.0, 0.0), Vector(0.0, 255.0, 0.0)))
    }
    "detect the contours of the 9 x 9 picture with 3 gray levels" in {
      val contours = Segmentation.probabilityContourDetection(
        Segmentation.genGrayScalePicture(9, 3),
        Segmentation.genDiscs(3).head
      )
      val z = 0.0
      val w = 255.0
      contours must_== Vector(
        Vector(z, z, z, z, z, z, z, z, z),
        Vector(z, z, w, w, z, w, w, z, z),
        Vector(z, w, w, w, z, w, w, z, z),
        Vector(z, w, w, z, z, w, w, z, z),
        Vector(z, z, z, z, z, w, w, z, z),
        Vector(z, w, w, w, w, w, w, z, z),
        Vector(z, w, w, w, w, w, z, z, z),
        Vector(z, z, z, z, z, z, z, z, z),
        Vector(z, z, z, z, z, z, z, z, z)
      )
    }
  }

  "The grouping by k-means" should {
    "replace each row of the image by the center of its cluster" in {
      val image = Vector(
        Vector(0.0, 0.0, 10.0),
        Vector(0.0, 2.0, 10.0),
        Vector(250.0, 250.0, 240.0),
        Vector(250.0, 248.0, 240.0)
      )
      Segmentation.groupContourDetection(image, 2, new Random(1L)) must_== Vector(
        Vector(0.0, 1.0, 10.0),
        Vector(0.0, 1.0, 10.0),
        Vector(250.0, 249.0, 240.0),
        Vector(250.0, 249.0, 240.0)
      )
    }
    "find the two clusters of points on a line" in {
      val points            = Vector(1.0, 2.0, 3.0, 10.0, 11.0, 12.0).map(Vector(_))
      val (centers, labels) = Segmentation.kMeans(points, 2, new Random(2L))
      (centers.map(_.head).sorted must_== Vector(2.0, 11.0)) and
        (labels.take(3).distinct must haveSize(1)) and (labels.drop(3).distinct must haveSize(1)) and
        (labels.head must_!= labels.last)
    }
  }

  "The pooling of regions of interest" should {
    val featureMap = Vector.tabulate(200, 100)((i, j) => Vector(if (i == 199 && j == 97) 50.0 else 1.0))
    val pooled     = RoiPooling.poolRois(featureMap, List((0.5, 0.2, 0.7, 0.4), (0.0, 0.0, 1.0, 1.0)), 3, 7)

    "pool the maximum 1 in every area of the first region" in {
      pooled.head must_== Vector.fill(3, 7)(1.0)
    }
    "pool the maximum 50 in the last area of the whole map" in {
      pooled(1) must_== Vector.fill(3, 7)(1.0).updated(2, Vector.fill(6)(1.0) :+ 50.0)
    }
  }
}
