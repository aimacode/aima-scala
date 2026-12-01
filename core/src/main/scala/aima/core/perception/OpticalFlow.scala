package aima.core.perception

/** Optical flow by the sum of squared differences (section 24.4.1 of the 3rd edition; 25.4.1 in the 4th edition),
  * after `sum_squared_difference` of aima-python.
  *
  * @author Donato Meoli
  */
object OpticalFlow {

  /** The image shifted cyclically by dy rows and dx columns (numpy's roll): shifted(i)(j) = image(i &minus;
    * dy)(j &minus; dx), the indices modulo the size.
    */
  def roll(image: Image, dy: Int, dx: Int): Image = {
    val (height, width) = (image.size, image.head.size)
    def wrap(a: Int, n: Int): Int = ((a % n) + n) % n
    Vector.tabulate(height, width)((i, j) => image(wrap(i - dy, height))(wrap(j - dx, width)))
  }

  /** The shift (dy, dx), with both in [&minus;maxShift, maxShift], of the second frame that minimizes the sum of
    * squared differences from the first one, and that sum; the first shift found on ties, dy before dx.
    */
  def sumSquaredDifference(frame1: Image, frame2: Image, maxShift: Int = 30): ((Int, Int), Double) = {
    require(frame1.size == frame2.size && frame1.head.size == frame2.head.size, "the frames must have the same size")
    val shifts = for {
      dy <- (-maxShift to maxShift).iterator
      dx <- (-maxShift to maxShift).iterator
    } yield {
      val shifted = roll(frame2, dy, dx)
      val ssd = frame1.indices.map { i =>
        frame1(i).indices.map(j => (frame1(i)(j) - shifted(i)(j)) * (frame1(i)(j) - shifted(i)(j))).sum
      }.sum
      ((dy, dx), ssd)
    }
    shifts.foldLeft(((0, 0), Double.PositiveInfinity)) { (best, candidate) =>
      if (candidate._2 < best._2) candidate else best
    }
  }
}
