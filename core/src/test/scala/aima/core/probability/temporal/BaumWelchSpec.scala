package aima.core.probability.temporal

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class BaumWelchSpec extends Specification {
  import HiddenMarkovModel.umbrella

  def close(a: List[Double], b: List[Double], tolerance: Double): Boolean =
    a.size == b.size && a.zip(b).forall { case (x, y) => math.abs(x - y) <= tolerance }

  "Baum-Welch" should {
    val observations = List(true, true, false, true, true, false, false, false, true, false, true, true)

    "never decrease the log likelihood of the observations" in {
      val likelihoods = (umbrella :: List(1, 2, 5, 10, 20).map(k => BaumWelch(umbrella, observations, k)))
        .map(BaumWelch.logLikelihood(_, observations))
      likelihoods.zip(likelihoods.tail).forall { case (earlier, later) => later >= earlier - 1e-9 } must beTrue
    }
    "learn valid distributions for the transitions, the prior and the sensor" in {
      val learned = BaumWelch(umbrella, observations, 20)
      (close(learned.transition.map(_.sum).toList, List(1.0, 1.0), 1e-9) must beTrue) and
        (learned.prior.sum must beCloseTo(1.0, 1e-9)) and
        (close(List(0, 1).map(i => learned.sensor(true)(i) + learned.sensor(false)(i)), List(1.0, 1.0), 1e-9) must
          beTrue)
    }
  }
}
