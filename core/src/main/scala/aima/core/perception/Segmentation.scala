package aima.core.perception

import scala.annotation.tailrec
import scala.collection.immutable.Queue
import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/** Segmentation of images into regions (section 24.2.4 of the 3rd edition; 25.2.4 in the 4th edition): synthetic
  * gray-scale pictures, the detection of boundaries by pairs of half discs, the grouping of pixels by k-means, and
  * the image as a graph whose minimum cut separates regions. After `gen_gray_scale_picture`, `gen_discs`,
  * `probability_contour_detection`, `group_contour_detection`, `image_to_graph`, `generate_edge_weight` and `Graph`
  * of aima-python.
  *
  * @author Donato Meoli
  */
object Segmentation {

  /** A size &times; size picture with level gray levels: the pixel (x, y) has the value (250 / (level &minus; 1))
    * &times; (max(x, y) level / size), in integer arithmetic, i.e., squares of growing gray from the upper left corner.
    */
  def genGrayScalePicture(size: Int, level: Int = 3): Image = {
    require(level > 0, "the number of levels must be positive")
    Vector.tabulate(size, size) { (x, y) =>
      if (level == 1) 0.0 else ((250 / (level - 1)) * (math.max(x, y) * level / size)).toDouble
    }
  }

  /** The pairs of half discs used by [[probabilityContourDetection]], for each of the scales initScale &times; (m +
    * 1), m = 0, ..., scales &minus; 1: the lower and the upper half, the left and the right half, and the four halves
    * cut along the diagonals, each disc a matrix of 255 inside and 0 outside.
    */
  def genDiscs(initScale: Int, scales: Int = 1): List[List[Image]] =
    (0 until scales).toList.map { m =>
      val scale  = initScale * (m + 1)
      val center = (scale - 1) / 2.0
      val white = Vector.tabulate(scale, scale) { (i, j) =>
        if ((i - center) * (i - center) + (j - center) * (j - center) <= center * center) 255.0 else 0.0
      }
      val lowerHalf = Vector.tabulate(scale, scale)((i, j) => if (i < (scale - 1) / 2) 0.0 else white(i)(j))
      val upperHalf = lowerHalf.reverse.map(_.reverse)
      val lower     = Vector.tabulate(scale, scale)((i, j) => if (j <= i) white(i)(j) else 0.0)
      val upper     = Vector.tabulate(scale, scale)((i, j) => if (j >= i) white(i)(j) else 0.0)
      List(lowerHalf, upperHalf, lowerHalf.transpose, upperHalf.transpose, lower, upper, lower.reverse, upper.reverse)
    }

  /** The contours found by the pairs of discs (consecutive in the list): a pixel at the center of a window of the
    * size of the discs is a contour (255) if, for some pair, the sum of the window weighted by the first disc
    * exceeds that weighted by the second one by more than the threshold, and 0 otherwise.
    */
  def probabilityContourDetection(image: Image, discs: List[Image], threshold: Double = 0.0): Image = {
    val step  = discs.head.size
    val pairs = discs.grouped(2).collect { case List(d1, d2) => (d1, d2) }.toList
    def weighted(x: Int, y: Int, disc: Image): Double =
      (for {
        i <- 0 until step
        j <- 0 until step
      } yield image(x + i)(y + j) * disc(i)(j)).sum
    val centers = (for {
      x <- 0 to image.size - step
      y <- 0 to image.head.size - step
      if pairs.map { case (d1, d2) => weighted(x, y, d1) - weighted(x, y, d2) }.max > threshold
    } yield (x + step / 2, y + step / 2)).toSet
    Vector.tabulate(image.size, image.head.size)((x, y) => if (centers.contains((x, y))) 255.0 else 0.0)
  }

  private def squaredDistance(a: Vector[Double], b: Vector[Double]): Double =
    a.zip(b).map { case (x, y) => (x - y) * (x - y) }.sum

  /** The k-means clustering of the points by Lloyd's algorithm, from k distinct points chosen at random as the
    * centers, until the assignment does not change or after maxIterations: the centers and the cluster of each
    * point (the nearest center, the first one on ties).
    */
  def kMeans(points: Vector[Vector[Double]], k: Int, random: Random, maxIterations: Int = 10)
      : (Vector[Vector[Double]], Vector[Int]) = {
    def assign(centers: Vector[Vector[Double]]): Vector[Int] =
      points.map(p => centers.indices.minBy(c => squaredDistance(p, centers(c))))

    def update(labels: Vector[Int], centers: Vector[Vector[Double]]): Vector[Vector[Double]] =
      centers.indices.toVector.map { c =>
        val members = points.indices.filter(labels(_) == c).map(points)
        if (members.isEmpty) centers(c) else members.transpose.map(_.sum / members.size).toVector
      }

    @tailrec def loop(centers: Vector[Vector[Double]], labels: Vector[Int], iteration: Int)
        : (Vector[Vector[Double]], Vector[Int]) =
      if (iteration >= maxIterations) (centers, labels)
      else {
        val next      = update(labels, centers)
        val newLabels = assign(next)
        if (newLabels == labels) (next, newLabels) else loop(next, newLabels, iteration + 1)
      }

    val initial = random.shuffle(points.distinct).take(k)
    loop(initial, assign(initial), 1)
  }

  /** The image with each row replaced by the center of its cluster, as aima-python does with OpenCV's k-means,
    * which takes the rows of the image as the points.
    */
  def groupContourDetection(image: Image, clusters: Int, random: Random): Image = {
    val (centers, labels) = kMeans(image, clusters, random)
    labels.map(centers)
  }

  /** The weight 255 &minus; |image(v1) &minus; image(v2)| of the edge between two pixels, given as (row, column). */
  def generateEdgeWeight(image: Image, v1: (Int, Int), v2: (Int, Int)): Double =
    255.0 - math.abs(image(v1._1)(v1._2) - image(v2._1)(v2._2))

  /** The pixels below and to the right of each pixel, the edges of the graph of the image. */
  def imageToGraph(image: Image): Map[(Int, Int), List[(Int, Int)]] =
    (for {
      x <- image.indices
      y <- image(x).indices
    } yield (x, y) -> List((x + 1, y), (x, y + 1)).filter { case (a, b) => a < image.size && b < image(x).size }).toMap
}

/** The graph of an image of section 24.2.4 (3rd edition; 25.2.4 in the 4th edition), after `Graph` of aima-python:
  * each pixel is linked to the pixels below and to its right, and each edge has a flow, initially the weight of
  * [[Segmentation.generateEdgeWeight]].
  */
final case class ImageGraph(image: Image, flow: Map[((Int, Int), (Int, Int)), Double]) {
  val graph: Map[(Int, Int), List[(Int, Int)]] = Segmentation.imageToGraph(image)

  /** Breadth-first search from s along the edges of positive flow: whether t is reached, and the edges explored, in
    * the order of the search.
    */
  def bfs(s: (Int, Int), t: (Int, Int)): (Boolean, List[((Int, Int), (Int, Int))]) = {
    @tailrec def loop(
        queue: Queue[(Int, Int)],
        visited: Set[(Int, Int)],
        parent: Vector[((Int, Int), (Int, Int))]
    ): (Set[(Int, Int)], Vector[((Int, Int), (Int, Int))]) =
      queue.dequeueOption match {
        case None => (visited, parent)
        case Some((u, rest)) =>
          val next = graph(u).filter(node => !visited.contains(node) && flow((u, node)) > 0.0)
          loop(rest.enqueueAll(next), visited ++ next, parent ++ next.map(node => (u, node)))
      }
    val (visited, parent) = loop(Queue(s), Set.empty, Vector.empty)
    (visited.contains(t), parent.toList)
  }

  /** The edges of the minimum cut between source and sink, as aima-python computes it: while the search reaches the
    * sink, the least flow on the edges it explored is subtracted from the flow of every edge that ends above and to
    * the left of the sink; the cut is made of the edges whose flow drops to 0 while their weight is positive.
    */
  def minCut(source: (Int, Int), sink: (Int, Int)): List[((Int, Int), (Int, Int))] = {
    @tailrec def loop(current: ImageGraph): ImageGraph = {
      val (reached, parent) = current.bfs(source, sink)
      if (!reached) current
      else {
        val pathFlow = parent.map(current.flow).min
        loop(current.copy(flow = current.flow.map {
          case (edge @ (_, (tx, ty)), f) => (edge, if (tx <= sink._1 && ty <= sink._2) f - pathFlow else f)
        }))
      }
    }
    val result = loop(this)
    ImageGraph.edges(image).filter(e => result.flow(e) == 0.0 && Segmentation.generateEdgeWeight(image, e._1, e._2) > 0.0)
  }
}

object ImageGraph {

  /** The edges of the graph of the image, by rows of pixels. */
  def edges(image: Image): List[((Int, Int), (Int, Int))] = {
    val graph = Segmentation.imageToGraph(image)
    (for {
      x <- image.indices.toList
      y <- image(x).indices.toList
      t <- graph((x, y))
    } yield ((x, y), t))
  }

  /** The graph of the image with the initial flows. */
  def apply(image: Image): ImageGraph =
    ImageGraph(image, edges(image).map { case (s, t) => ((s, t), Segmentation.generateEdgeWeight(image, s, t)) }.toMap)
}
