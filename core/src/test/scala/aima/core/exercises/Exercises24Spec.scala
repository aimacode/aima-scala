package aima.core.exercises

import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering

/**
 * Tests of the exercises of chapter 24 (Perception) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises24Spec extends Specification {

  def round(x: Double, digits: Int): Double = math.round(x * math.pow(10, digits.toDouble)) / math.pow(10, digits.toDouble)

  // 24-Perception/ex_5
  "ch24_ex5: a stereo pair with a 1 m baseline sees a point 16 m away with a disparity of 51.2 pixels" in {
    // meters: the side of a pixel, the focal length and the baseline
    val (pixel, f, b)                     = (0.1 / 512, 0.16, 1.0)
    def disparityPixels(z: Double): Double = f * b / z / pixel
    def depth(pixels: Double): Double      = f * b / (pixels * pixel)
    round(disparityPixels(16), 1) must beEqualTo(51.2) // as in the community answer
    round(16 * 16 * pixel / (f * b), 2) must beEqualTo(0.31) // as in the community answer
    round(depth(51.2 - 1), 2) must beEqualTo(16.32) // as in the community answer
    round(depth(1), 1) must beEqualTo(819.2) // as in the community answer
  }

  // 24-Perception/ex_8
  "ch24_ex8: the bottle hides E from camera X and D from camera Y, and B has the largest disparity" in {
    // positions measured on the top view of the figure (bottle-stereo.svg)
    val cameras          = Map('X' -> ((50.8, 895.6)), 'Y' -> ((50.8, 520.8)))
    val points           = Map('A' -> ((1024.8, 862.2)), 'B' -> ((945.5, 704.5)), 'C' -> ((1026.9, 539.6)),
      'D' -> ((2356.9, 1020.8)), 'E' -> ((2356.9, 367.3)))
    val (center, radius) = ((1149.5, 699.8), 204.0)
    // the image coordinate with f = 1, positive toward the top of the figure
    def u(camera: Char, point: (Double, Double)): Double = {
      val (cx, cy) = cameras(camera)
      (point._2 - cy) / (point._1 - cx)
    }
    def bottleInterval(camera: Char): (Double, Double) = {
      val (cx, cy) = cameras(camera)
      val d        = math.hypot(center._1 - cx, center._2 - cy)
      val (a, h)   = (math.atan2(center._2 - cy, center._1 - cx), math.asin(radius / d))
      (math.tan(a - h), math.tan(a + h))
    }
    def hidden(camera: Char, name: Char): Boolean = {
      val (lo, hi) = bottleInterval(camera)
      "DE".contains(name) && lo < u(camera, points(name)) && u(camera, points(name)) < hi
    }
    "ABCDE".filter(hidden('X', _)) must beEqualTo("E") // as in the community answer
    "ABCDE".filter(hidden('Y', _)) must beEqualTo("D") // as in the community answer
    "DABC".toList.map(n => round(u('X', points(n)), 2)) must beEqualTo(List(0.05, -0.03, -0.21, -0.36)) // as in the community answer
    "ABCE".toList.map(n => round(u('Y', points(n)), 2)) must beEqualTo(List(0.35, 0.21, 0.02, -0.07)) // as in the community answer
    val disparity = "ABC".toList.map(n => n -> (u('Y', points(n)) - u('X', points(n)))).toMap
    (round(disparity('A'), 3), round(disparity('C'), 3)) must beEqualTo((0.385, 0.384)) // as in the community answer
    round(disparity('B'), 2) must beEqualTo(0.42) // as in the community answer
    disparity.maxBy(_._2)._1 must beEqualTo('B') // as in the community answer
    round(disparity('B') / disparity('A') - 1, 2) must beEqualTo(0.09) // as in the community answer: 9% farther
    val baseline = cameras('X')._2 - cameras('Y')._2
    round(baseline / (center._1 - cameras('X')._1), 2) must beEqualTo(0.34) // as in the community answer
  }
}
