package aima.core.probability.temporal

/** A Kalman filter for a linear-Gaussian dynamical system, with the transition and the sensor models
  *
  * x<sub>t+1</sub> = F x<sub>t</sub> + noise of covariance &Sigma;<sub>x</sub>, z<sub>t</sub> = H x<sub>t</sub> +
  * noise of covariance &Sigma;<sub>z</sub>.
  *
  * Section 15.4 (3rd edition; 14.4 in the 4th edition), after `KalmanFilter` of aima-python. The forward message is
  * a Gaussian, given by its mean &mu; and covariance &Sigma;, and the update of equation 15.22 (3rd edition; 14.22
  * in the 4th edition) is
  *
  * &mu;<sub>t+1</sub> = F &mu;<sub>t</sub> + K<sub>t+1</sub>(z<sub>t+1</sub> &minus; H F &mu;<sub>t</sub>),
  * &Sigma;<sub>t+1</sub> = (I &minus; K<sub>t+1</sub> H)(F &Sigma;<sub>t</sub> F<sup>T</sup> +
  * &Sigma;<sub>x</sub>),
  *
  * with the Kalman gain K<sub>t+1</sub> = (F &Sigma;<sub>t</sub> F<sup>T</sup> + &Sigma;<sub>x</sub>)
  * H<sup>T</sup>(H(F &Sigma;<sub>t</sub> F<sup>T</sup> + &Sigma;<sub>x</sub>)H<sup>T</sup> +
  * &Sigma;<sub>z</sub>)<sup>&minus;1</sup>. Matrices are vectors of rows.
  *
  * @author Donato Meoli
  */
final case class KalmanFilter(
    f: Vector[Vector[Double]],
    h: Vector[Vector[Double]],
    sigmaX: Vector[Vector[Double]],
    sigmaZ: Vector[Vector[Double]]
) {
  import KalmanFilter._
  import Matrix._

  /** The time update: the Gaussian one step forward through the transition model. */
  def predict(mean: Vector[Double], cov: Vector[Vector[Double]]): (Vector[Double], Vector[Vector[Double]]) =
    (times(f, mean), add(multiply(multiply(f, cov), f.transpose), sigmaX))

  /** The measurement update: the Gaussian conditioned on the observation z. */
  def update(mean: Vector[Double], cov: Vector[Vector[Double]], z: Vector[Double])
      : (Vector[Double], Vector[Vector[Double]]) = {
    val k          = multiply(multiply(cov, h.transpose), inverse(add(multiply(multiply(h, cov), h.transpose), sigmaZ)))
    val innovation = z.zip(times(h, mean)).map { case (a, b) => a - b }
    val newMean    = mean.zip(times(k, innovation)).map { case (a, b) => a + b }
    val newCov     = multiply(subtract(identity(mean.size), multiply(k, h)), cov)
    (newMean, newCov)
  }

  /** One step of filtering: the prediction followed by the update with the new observation. */
  def filter(mean: Vector[Double], cov: Vector[Vector[Double]], z: Vector[Double])
      : (Vector[Double], Vector[Vector[Double]]) = {
    val (predictedMean, predictedCov) = predict(mean, cov)
    update(predictedMean, predictedCov, z)
  }

  /** The filtered Gaussians (mean, covariance) after each observation, from the prior N(mean0, cov0). */
  def run(mean0: Vector[Double], cov0: Vector[Vector[Double]], observations: List[Vector[Double]])
      : List[(Vector[Double], Vector[Vector[Double]])] =
    observations.scanLeft((mean0, cov0)) { case ((mean, cov), z) => filter(mean, cov, z) }.tail
}

object KalmanFilter {

  def add(a: Vector[Vector[Double]], b: Vector[Vector[Double]]): Vector[Vector[Double]] =
    a.zip(b).map { case (ra, rb) => ra.zip(rb).map { case (x, y) => x + y } }

  def subtract(a: Vector[Vector[Double]], b: Vector[Vector[Double]]): Vector[Vector[Double]] =
    a.zip(b).map { case (ra, rb) => ra.zip(rb).map { case (x, y) => x - y } }
}
