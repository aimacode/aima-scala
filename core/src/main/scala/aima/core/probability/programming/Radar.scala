package aima.core.probability.programming

import aima.core.probability.programming.RandomDistributions._
import aima.core.probability.temporal.Matrix

import scala.util.Random

/** An aircraft, with the time step at which it enters the scene and its state (x, y, v<sub>x</sub>, v<sub>y</sub>) at
  * each time step in which it is in flight.
  *
  * @author Donato Meoli
  */
final case class Aircraft(entryTime: Int, track: Map[Int, Vector[Double]])

/** A blip at a time step, produced by the aircraft of the given index or a false alarm (source None). */
final case class Blip(time: Int, source: Option[Int], z: Vector[Double])

final case class RadarWorld(aircraft: Vector[Aircraft], blips: List[Blip])

/**
  * <pre>
  * #Aircraft(EntryTime = t) ~ Poisson(&lambda;<sub>a</sub>)
  * Exits(a, t) ~ if InFlight(a, t) then Boolean(&alpha;<sub>e</sub>)
  * InFlight(a, t) = (t = EntryTime(a)) &or; (InFlight(a, t &minus; 1) &and; &not; Exits(a, t &minus; 1))
  * X(a, t) ~ if t = EntryTime(a) then InitX()
  *   else if InFlight(a, t) then N(F X(a, t &minus; 1), &Sigma;<sub>x</sub>)
  * #Blip(Source = a, Time = t) ~ if InFlight(a, t) then Bernoulli(DetectionProb(X(a, t)))
  * #Blip(Time = t) ~ Poisson(&lambda;<sub>f</sub>)
  * Z(b) ~ if Source(b) = null then UniformZ(R) else N(H X(Source(b), Time(b)), &Sigma;<sub>z</sub>)
  * </pre>
  *
  * Figure 15.9 in the 4th edition (not in the 3rd edition).
  *
  * [[generate]] samples the given number of time steps: at each step the aircraft in flight exit with probability
  * &alpha;<sub>e</sub> or move by the linear-Gaussian model, Poisson(&lambda;<sub>a</sub>) aircraft enter at a
  * uniform position of the region with zero velocity (InitX), each aircraft in flight produces a blip with
  * probability DetectionProb(X), and Poisson(&lambda;<sub>f</sub>) false alarms appear uniformly in the region. The
  * covariances &Sigma;<sub>x</sub> and &Sigma;<sub>z</sub> are diagonal, given by their variances; the default F
  * moves an aircraft by its velocity and the default H observes its position.
  */
object Radar {
  val constantVelocity: Vector[Vector[Double]] =
    Vector(Vector(1.0, 0.0, 1.0, 0.0), Vector(0.0, 1.0, 0.0, 1.0), Vector(0.0, 0.0, 1.0, 0.0), Vector(0.0, 0.0, 0.0, 1.0))
  val position: Vector[Vector[Double]] = Vector(Vector(1.0, 0.0, 0.0, 0.0), Vector(0.0, 1.0, 0.0, 0.0))

  def generate(
      steps: Int,
      random: Random,
      aircraftRate: Double = 0.3,
      exitProbability: Double = 0.1,
      falseAlarmRate: Double = 1.0,
      f: Vector[Vector[Double]] = constantVelocity,
      transitionVariances: Vector[Double] = Vector(0.1, 0.1, 0.5, 0.5),
      h: Vector[Vector[Double]] = position,
      sensorVariances: Vector[Double] = Vector(1.0, 1.0),
      region: ((Double, Double), (Double, Double)) = ((0.0, 100.0), (0.0, 100.0)),
      detectionProbability: Vector[Double] => Double = (_: Vector[Double]) => 0.9
  ): RadarWorld = {
    val ((x0, x1), (y0, y1)) = region
    def uniformZ(): Vector[Double] = Vector(uniformReal(x0, x1, random), uniformReal(y0, y1, random))

    val (world, _) = (0 until steps).foldLeft((RadarWorld(Vector.empty, Nil), List.empty[Int])) {
      case ((current, inFlight), t) =>
        val (staying, moved) = inFlight.foldLeft((List.empty[Int], current.aircraft)) {
          case ((stay, aircraft), i) =>
            if (boolean(exitProbability, random)) (stay, aircraft)
            else {
              val a = aircraft(i)
              val x = diagonalNormal(Matrix.times(f, a.track(t - 1)), transitionVariances, random)
              (i :: stay, aircraft.updated(i, a.copy(track = a.track.updated(t, x))))
            }
        }
        val entering = Vector.fill(poisson(aircraftRate, random))(Aircraft(t, Map(t -> (uniformZ() ++ Vector(0.0, 0.0)))))
        val all      = moved ++ entering
        val flying   = staying.reverse ++ (moved.size until all.size)
        val detected = flying.flatMap { i =>
          val x = all(i).track(t)
          if (boolean(detectionProbability(x), random))
            List(Blip(t, Some(i), diagonalNormal(Matrix.times(h, x), sensorVariances, random)))
          else Nil
        }
        val falseAlarms = List.fill(poisson(falseAlarmRate, random))(Blip(t, None, uniformZ()))
        (RadarWorld(all, current.blips ++ detected ++ falseAlarms), flying)
    }
    world
  }
}
