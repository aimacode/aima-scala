package aima.core.probability.programming

import aima.core.probability.programming.RandomDistributions._

import scala.util.Random

/**
 * A seismic event, with its location as (latitude, longitude) in degrees, its depth in km and its magnitude.
 *
 * @author Donato Meoli
 */
final case class SeismicEvent(
    time: Double,
    earthquake: Boolean,
    location: (Double, Double),
    depth: Double,
    magnitude: Double
)

/** A detection at a station, of an event or of noise (event None). */
final case class Detection(station: Int, event: Option[SeismicEvent], onsetTime: Double, amplitude: Double)

final case class SeismicWorld(events: List[SeismicEvent], detections: List[Detection])

/**
  * <pre>
  * #SeismicEvents ~ Poisson(T &lowast; &lambda;<sub>e</sub>)
  * Time(e) ~ UniformReal(0, T)
  * EarthQuake(e) ~ Boolean(0.999)
  * Location(e) ~ if Earthquake(e) then SpatialPrior() else UniformEarth()
  * Depth(e) ~ if Earthquake(e) then UniformReal(0, 700) else Exactly(0)
  * Magnitude(e) ~ Exponential(log(10))
  * Detected(e, p, s) ~ Logistic(weights(s, p), Magnitude(e), Depth(e), Dist(e, s))
  * #Detections(site = s) ~ Poisson(T &lowast; &lambda;<sub>f</sub>(s))
  * #Detections(event = e, phase = p, station = s) = if Detected(e, p, s) then 1 else 0
  * OnsetTime(a, s) if (event(a) = null) then ~ UniformReal(0, T)
  *   else = Time(event(a)) + GeoTT(Dist(event(a), s), Depth(event(a)), phase(a))
  *          + Laplace(&mu;<sub>t</sub>(s), &sigma;<sub>t</sub>(s))
  * Amplitude(a, s) if (event(a) = null) then ~ NoiseAmpModel(s)
  *   else = AmpModel(Magnitude(event(a)), Dist(event(a), s), Depth(event(a)), phase(a))
  * Azimuth(a, s) if (event(a) = null) then ~ UniformReal(0, 360)
  *   else = GeoAzimuth(Location(event(a)), Depth(event(a)), phase(a), Site(s))
  *          + Laplace(0, &sigma;<sub>a</sub>(s))
  * Slowness(a, s) if (event(a) = null) then ~ UniformReal(0, 20)
  *   else = GeoSlowness(Location(event(a)), Depth(event(a)), phase(a), Site(s))
  *          + Laplace(0, &sigma;<sub>s</sub>(s))
  * ObservedPhase(a, s) ~ CategoricalPhaseModel(phase(a))
  * </pre>
  *
  * Figure 15.6 in the 4th edition (not in the 3rd edition).
  *
  * [[generate]] samples a world of the model over t seconds for stations at the given locations. The simplifications
  * are those of the figure and a few more: one phase, a constant wave speed of 8 km/s in place of the travel-time
  * model GeoTT, the same detection weights and noise rate at every station (a logistic in magnitude, depth and
  * distance), a log-normal amplitude, and no azimuth, slowness or observed phase. The spatial prior of earthquakes
  * is uniform on the earth unless another one is given.
  */
object NetVisa {
  val EarthRadius: Double = 6371.0
  val WaveSpeed: Double   = 8.0

  /** The distance in km between two points given as (latitude, longitude) in degrees. */
  def greatCircleDistance(a: (Double, Double), b: (Double, Double)): Double = {
    val (lat1, lon1) = (math.toRadians(a._1), math.toRadians(a._2))
    val (lat2, lon2) = (math.toRadians(b._1), math.toRadians(b._2))
    val c            = math.sin(lat1) * math.sin(lat2) + math.cos(lat1) * math.cos(lat2) * math.cos(lon1 - lon2)
    EarthRadius * math.acos(math.max(-1.0, math.min(1.0, c)))
  }

  /** A point uniformly distributed on the surface of the earth. */
  def uniformEarth(random: Random): (Double, Double) =
    (math.toDegrees(math.asin(uniformReal(-1.0, 1.0, random))), uniformReal(-180.0, 180.0, random))

  def generate(
      stations: List[(Double, Double)],
      random: Random,
      t: Double = 3600.0,
      eventRate: Double = 1.0 / 1800.0,
      noiseRate: Double = 1.0 / 600.0,
      spatialPrior: Random => (Double, Double) = uniformEarth
  ): SeismicWorld = {
    val events = List.fill(poisson(t * eventRate, random)) {
      val time       = uniformReal(0.0, t, random)
      val earthquake = boolean(0.999, random)
      val location   = if (earthquake) spatialPrior(random) else uniformEarth(random)
      val depth      = if (earthquake) uniformReal(0.0, 700.0, random) else 0.0
      SeismicEvent(time, earthquake, location, depth, exponential(math.log(10.0), random))
    }
    val detections = stations.zipWithIndex.flatMap {
      case (site, s) =>
        val signals = events.flatMap { e =>
          val distance = greatCircleDistance(e.location, site)
          val pDetect  = 1.0 / (1.0 + math.exp(-(2.0 * e.magnitude - 0.001 * e.depth - 0.0005 * distance)))
          if (boolean(pDetect, random))
            List(
              Detection(
                s,
                Some(e),
                e.time + distance / WaveSpeed + laplace(0.0, 1.0, random),
                math.exp(e.magnitude - distance / 5000.0 + normal(0.0, 0.5, random))
              )
            )
          else Nil
        }
        val noise = List.fill(poisson(t * noiseRate, random)) {
          val onset = uniformReal(0.0, t, random)
          Detection(s, None, onset, math.exp(normal(-1.0, 0.5, random)))
        }
        signals ++ noise
    }
    SeismicWorld(events, detections)
  }
}
