package aima.core.perception

import org.specs2.mutable.Specification

import scala.util.Random

/** The edge cases of perception: a constant image, an image of a single pixel or of a single cell, no shift, a
  * single point, and no regions of interest.
  *
  * @author Donato Meoli
  */
class PerceptionEdgeCasesSpec extends Specification {
  val flat: Image = Vector.fill(16, 16)(0.0)

  "Edge detection" should {
    "find no edges in a flat image, with every detector" in {
      List(
        EdgeDetection.gradientEdgeDetector(flat),
        EdgeDetection.gaussianDerivativeEdgeDetector(flat),
        EdgeDetection.laplacianEdgeDetector(flat)
      ).forall(_.flatten.forall(_ == 0.0)) must beTrue
    }
    "give an image of a single pixel no gradient, and no edge" in {
      val pixel = Vector(Vector(5.0))
      (EdgeDetection.gradient(pixel) must_== ((Vector(Vector(0.0)), Vector(Vector(0.0))))) and
        (EdgeDetection.gradientEdgeDetector(pixel) must_== Vector(Vector(0.0)))
    }
  }

  "The histogram of oriented gradients" should {
    "be 0 for a constant image" in {
      EdgeDetection.hog(Vector.fill(16, 16)(3.0)).forall(_ == 0.0) must beTrue
    }
    "be the histogram of the only cell of an image of a single cell" in {
      val ramp = Vector.tabulate(8, 8)((_, c) => c.toDouble)
      val h    = EdgeDetection.hog(ramp)
      // a horizontal ramp has gradients of orientation 0, all in the first bin
      (h.size must_== 9) and (h.head must beGreaterThan(0.0)) and (h.tail.forall(_ == 0.0) must beTrue)
    }
  }

  "The optical flow" should {
    "be the shift (0, 0) when no shift is allowed" in {
      val frame = Vector.tabulate(4, 4)((r, c) => (r * 4 + c).toDouble)
      OpticalFlow.sumSquaredDifference(frame, OpticalFlow.roll(frame, 1, 0), maxShift = 0)._1 must_== ((0, 0))
    }
  }

  "Segmentation" should {
    "cluster a single point on itself" in {
      Segmentation.kMeans(Vector(Vector(1.0, 2.0)), 1, new Random(1L)) must_== ((Vector(Vector(1.0, 2.0)), Vector(0)))
    }
    "find no contours in a constant image, and a single cluster of its rows" in {
      val constant = Vector.fill(6, 6)(7.0)
      (Segmentation.probabilityContourDetection(constant, Segmentation.genDiscs(3).head).flatten.forall(_ == 0.0) must
        beTrue) and
        (Segmentation.groupContourDetection(constant, 2, new Random(2L)) must_== constant)
    }
  }

  "ROI pooling" should {
    val featureMap = Vector(Vector(Vector(1.0), Vector(4.0)), Vector(Vector(3.0), Vector(2.0)))
    "pool the maximum of the whole map into a single value" in {
      RoiPooling.poolRoi(featureMap, (0.0, 0.0, 1.0, 1.0), 1, 1) must_== Vector(Vector(4.0))
    }
    "pool nothing without regions of interest" in {
      RoiPooling.poolRois(featureMap, Nil, 1, 1) must beEmpty
    }
  }
}
