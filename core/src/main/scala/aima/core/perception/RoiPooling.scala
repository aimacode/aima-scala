package aima.core.perception

import scala.math.Ordering.Double.TotalOrdering

/** The pooling of regions of interest of the Faster R-CNN object detector (section 25.5 of the 4th edition; not in
  * the 3rd edition), after `pool_roi` and `pool_rois` of aima-python. A feature map is indexed by row, column and
  * channel, and a region of interest is given by the fractions (row min, column min, row max, column max) of the
  * height and width of the map.
  *
  * @author Donato Meoli
  */
object RoiPooling {

  type FeatureMap = Vector[Vector[Vector[Double]]]

  /** The region divided into pooledHeight &times; pooledWidth areas of equal size (the last row and column of areas
    * taking the rest), and the maximum of each area over its pixels and channels.
    */
  def poolRoi(featureMap: FeatureMap, roi: (Double, Double, Double, Double), pooledHeight: Int, pooledWidth: Int)
      : Image = {
    val (height, width) = (featureMap.size, featureMap.head.size)
    val hStart          = (height * roi._1).toInt
    val wStart          = (width * roi._2).toInt
    val hEnd            = (height * roi._3).toInt
    val wEnd            = (width * roi._4).toInt
    val (regionHeight, regionWidth) = (hEnd - hStart, wEnd - wStart)
    val (hStep, wStep)              = (regionHeight / pooledHeight, regionWidth / pooledWidth)
    Vector.tabulate(pooledHeight, pooledWidth) { (i, j) =>
      val rowEnd    = if (i + 1 < pooledHeight) (i + 1) * hStep else regionHeight
      val columnEnd = if (j + 1 < pooledWidth) (j + 1) * wStep else regionWidth
      (for {
        r <- hStart + i * hStep until hStart + rowEnd
        c <- wStart + j * wStep until wStart + columnEnd
        v <- featureMap(r)(c)
      } yield v).max
    }
  }

  /** The pooling of each region of interest. */
  def poolRois(featureMap: FeatureMap, rois: List[(Double, Double, Double, Double)], pooledHeight: Int, pooledWidth: Int)
      : List[Image] =
    rois.map(poolRoi(featureMap, _, pooledHeight, pooledWidth))
}
