package aima.core.probability.temporal

/** A hidden Markov model in the matrix form of section 15.3 (3rd edition; 14.3 in the 4th edition), with the states
  * numbered 0, ..., S - 1:
  *
  *   - transition(i)(j) = P(X<sub>t</sub> = j | X<sub>t-1</sub> = i), the S &times; S matrix T;
  *   - sensor(e)(i) = P(e | X<sub>t</sub> = i), the diagonal of the matrix O for the evidence e;
  *   - prior(i) = P(X<sub>0</sub> = i).
  *
  * FORWARD and BACKWARD are equations 15.12 and 15.13 of the 3rd edition (14.12 and 14.13 of the 4th edition):
  * f<sub>1:t+1</sub> = &alpha; O<sub>t+1</sub> T<sup>T</sup> f<sub>1:t</sub> and b<sub>k+1:t</sub> =
  * T O<sub>k+1</sub> b<sub>k+2:t</sub>.
  *
  * @author Donato Meoli
  */
final case class HiddenMarkovModel[E](
    transition: Vector[Vector[Double]],
    sensor: Map[E, Vector[Double]],
    prior: Vector[Double]
) {
  def numberOfStates: Int = prior.size

  def observation(e: E): Vector[Vector[Double]] = Matrix.diagonal(sensor(e))

  def forward(f: Vector[Double], e: E): Vector[Double] =
    Matrix.normalize(Matrix.pointwise(sensor(e), Matrix.times(transition.transpose, f)))

  def backward(b: Vector[Double], e: E): Vector[Double] = Matrix.times(transition, Matrix.pointwise(sensor(e), b))
}

object HiddenMarkovModel {

  /** The umbrella world of figure 15.2 (3rd edition; 14.2 in the 4th edition): state 0 is rain and state 1 is no
    * rain, and the evidence is whether the umbrella appears.
    */
  val umbrella: HiddenMarkovModel[Boolean] = HiddenMarkovModel(
    Vector(Vector(0.7, 0.3), Vector(0.3, 0.7)),
    Map(true -> Vector(0.9, 0.2), false -> Vector(0.1, 0.8)),
    Vector(0.5, 0.5)
  )
}
