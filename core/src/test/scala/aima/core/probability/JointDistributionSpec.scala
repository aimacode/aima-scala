package aima.core.probability

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class JointDistributionSpec extends Specification {
  val x: RandomVariable[Int] = RandomVariable("X", List(0, 1, 2))
  val y: RandomVariable[Int] = RandomVariable("Y", List(0, 1))

  val pXY: JointDistribution[Int] = JointDistribution(
    List(x, y),
    Map(List(0, 0) -> 0.25, List(0, 1) -> 0.5, List(1, 1) -> 0.125, List(2, 1) -> 0.125)
  )

  def binary(name: String): RandomVariable[Int] = RandomVariable(name, List(0, 1))
  val (w, x2, y2, z) = (binary("W"), binary("X"), binary("Y"), binary("Z"))

  val q: JointDistribution[Int] = JointDistribution(
    List(w, x2, y2, z),
    Map(
      List(0, 1, 1, 0) -> 0.12,
      List(1, 0, 1, 1) -> 0.4,
      List(0, 0, 1, 1) -> 0.5,
      List(0, 0, 1, 0) -> 0.05,
      List(0, 0, 0, 0) -> 0.675,
      List(1, 1, 1, 0) -> 0.3
    )
  )

  "Enumerate-Joint" should {
    "sum the rows of P consistent with the evidence" in {
      (pXY.enumerateJoint(List(y), Map(x -> 0)) must beCloseTo(0.75, 1e-12)) and
        (pXY.enumerateJoint(List(x), Map(y -> 1)) must beCloseTo(0.75, 1e-12))
    }
    "sum the rows of a joint distribution over four variables" in {
      (q.enumerateJoint(List(w), Map(x2 -> 0, y2 -> 0, z -> 1)) must beCloseTo(0.0, 1e-12)) and
        (q.enumerateJoint(List(w), Map(x2 -> 0, y2 -> 0, z -> 0)) must beCloseTo(0.675, 1e-12)) and
        (q.enumerateJoint(List(w), Map(x2 -> 0, y2 -> 1, z -> 1)) must beCloseTo(0.9, 1e-12)) and
        (q.enumerateJoint(List(y2), Map(w -> 1, x2 -> 0, z -> 1)) must beCloseTo(0.4, 1e-12)) and
        (q.enumerateJoint(List(z), Map(w -> 0, x2 -> 0, y2 -> 0)) must beCloseTo(0.675, 1e-12)) and
        (q.enumerateJoint(List(z), Map(w -> 1, x2 -> 1, y2 -> 1)) must beCloseTo(0.3, 1e-12))
    }
    "give the same probability as P(e) on a partial event" in {
      q.p(Map(x2 -> 0, y2 -> 1)) must beCloseTo(0.95, 1e-12)
    }
  }

  "Enumerate-Joint-Ask" should {
    "give P(X | Y = 1) = <0.667, 0.167, 0.167>" in {
      val d = pXY.ask(x, Map(y -> 1))
      (d(0) must beCloseTo(2.0 / 3, 1e-9)) and (d(1) must beCloseTo(1.0 / 6, 1e-9)) and
        (d(2) must beCloseTo(1.0 / 6, 1e-9))
    }
    "give P(Cavity | toothache) = <0.6, 0.4> in the dentist domain" in {
      import DentistDomain._
      joint.ask(cavity, Map(toothache -> true))(true) must beCloseTo(0.6, 1e-9)
    }
  }

  "Independence" should {
    "hold for the uniform joint distribution of two binary variables" in {
      val uniform = JointDistribution(List(w, z), Map(List(0, 0) -> 0.25, List(0, 1) -> 0.25, List(1, 1) -> 0.25,
        List(1, 0) -> 0.25))
      (uniform.ask(w, Map(z -> 1))(0) must beCloseTo(0.5, 1e-12)) and (uniform.isIndependent(List(w, z)) must beTrue)
    }
    "fail when the distribution of X changes with Y" in {
      val dependent = JointDistribution(List(w, z), Map(List(0, 0) -> 0.25, List(0, 1) -> 0.5, List(1, 1) -> 0.125,
        List(1, 0) -> 0.125))
      dependent.isIndependent(List(w, z)) must beFalse
    }
    "fail for Toothache and Cavity, and hold for Toothache and Catch given Cavity" in {
      import DentistDomain._
      val conditional = List(true, false).forall { c =>
        val evidence = Map(cavity -> c)
        math.abs(
          joint.p(evidence.updated(toothache, true).updated(catchVariable, true)) / joint.p(evidence) -
            joint.p(evidence.updated(toothache, true)) / joint.p(evidence) *
              (joint.p(evidence.updated(catchVariable, true)) / joint.p(evidence))
        ) < 1e-9
      }
      (joint.isIndependent(List(toothache, cavity)) must beFalse) and (conditional must beTrue)
    }
    "hold for Weather and Cavity up to the rounding of the products 0.2 * 0.6, ... (section 12.4)" in {
      val cavity  = RandomVariable("Cavity", List("true", "false"))
      val weather = RandomVariable("Weather", List("sunny", "rain", "cloudy", "snow"))
      val pWeather = Map("sunny" -> 0.6, "rain" -> 0.1, "cloudy" -> 0.29, "snow" -> 0.01)
      val table = for {
        (c, p) <- Map("true" -> 0.2, "false" -> 0.8)
        (w, q) <- pWeather
      } yield (List(c, w), p * q)
      val joint = JointDistribution(List(cavity, weather), table)
      val moved = JointDistribution(
        List(cavity, weather),
        table.updated(List("true", "sunny"), 0.2 * 0.6 + 0.01).updated(List("true", "rain"), 0.2 * 0.1 - 0.01)
      )
      (joint.isIndependent(List(cavity, weather)) must beTrue) and
        (moved.isIndependent(List(cavity, weather)) must beFalse)
    }
  }

  "A probability distribution" should {
    "be normalized from weights proportional to its probabilities" in {
      val d: Distribution[String] = Distribution.normalize(Map("a" -> 1.0, "b" -> 3.0))
      (d("a") must beCloseTo(0.25, 1e-12)) and (d("b") must beCloseTo(0.75, 1e-12)) and
        (d.values.sum must beCloseTo(1.0, 1e-12))
    }
    "be sampled in proportion to the weights" in {
      val random  = new scala.util.Random(3L)
      val samples = List.fill(4000)(Distribution.sample(List("a" -> 1.0, "b" -> 3.0), random))
      (samples.count(_ == "b").toDouble / samples.size must beCloseTo(0.75, 0.03)) and
        (Distribution.sample(List("only" -> 2.0), random) must_== "only")
    }
  }
}
