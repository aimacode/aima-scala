package aima.core.exercises

import aima.core.nlp.CountingProbDist
import org.specs2.mutable.Specification

/**
 * Tests of the exercises new in the 4th edition, chapter 23 (Natural Language Processing), of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises4e23Spec extends Specification {

  def close(x: Double, y: Double, tolerance: Double = 1e-12): Boolean = math.abs(x - y) <= tolerance

  // 4e/23/LPCS
  "ch4e23_ex1: Laplace smoothing with alpha gives (x_w + alpha) / (N + alpha d), nearer 1 / d as alpha grows" in {
    val corpus     = "the cat sat on the mat and the dog sat on the log".split(" ").toList
    val vocabulary = corpus.toSet ++ Set("bird", "tree")
    val (n, d)     = (corpus.size, vocabulary.size)
    def laplace(w: String, alpha: Int): Double = (corpus.count(_ == w) + alpha).toDouble / (n + alpha * d)
    // CountingProbDist with default alpha gives (x_w + alpha) / (N + alpha d)
    List(0, 1, 2, 5).forall { alpha =>
      val smoothed = vocabulary.foldLeft(CountingProbDist.empty[String](alpha))(_ smoothFor _)
      val dist     = smoothed.addAll(corpus)
      vocabulary.forall(w => close(dist(w), laplace(w, alpha)))
    } must beTrue
    // a larger alpha moves every estimate towards the uniform 1 / d
    vocabulary.forall { w =>
      val gaps = List(0, 1, 2, 5, 100).map(alpha => math.abs(laplace(w, alpha) - 1.0 / d))
      gaps.zip(gaps.tail).forall { case (x, y) => x >= y }
    } must beTrue
  }
}
