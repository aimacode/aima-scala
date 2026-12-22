package aima.core.probability.temporal

import aima.core.probability.Distribution

import scala.util.Random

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

  /** The likelihood P(e<sub>1:t</sub>) of the evidence sequence (section 14.2.1 of the 4th edition), by the forward
    * recursion without the normalization: the message l<sub>1:t</sub> = P(X<sub>t</sub>, e<sub>1:t</sub>) follows
    * l<sub>1:t+1</sub> = O<sub>t+1</sub> T<sup>T</sup> l<sub>1:t</sub> from the prior, and the likelihood is the sum
    * of the entries of the last message (1 for no evidence). In the umbrella world, P(u<sub>1</sub>) = 0.5 &times;
    * 0.9 + 0.5 &times; 0.2 = 0.55.
    */
  def likelihood(ev: List[E]): Double =
    ev.foldLeft(prior)((l, e) => Matrix.pointwise(sensor(e), Matrix.times(transition.transpose, l))).sum

  /** A run of the model: X<sub>0</sub> drawn from the given distribution (the prior by default), then for t = 1, ...,
    * steps a transition and an evidence drawn from the sensor model; the states X<sub>1</sub>, ..., X<sub>steps</sub>
    * and the evidence e<sub>1</sub>, ..., e<sub>steps</sub>.
    */
  def sample(steps: Int, random: Random, start: Vector[Double] = prior): (List[Int], List[E]) = {
    val symbols = sensor.keys.toList
    def draw[V](weighted: List[(V, Double)]): V = Distribution.sample(weighted.filter(_._2 > 0), random)
    val x0 = draw(start.toList.zipWithIndex.map(_.swap))
    val (states, evidence, _) = (1 to steps).foldLeft((List.empty[Int], List.empty[E], x0)) {
      case ((xs, es, i), _) =>
        val j = draw(transition(i).toList.zipWithIndex.map(_.swap))
        (j :: xs, draw(symbols.map(e => (e, sensor(e)(j)))) :: es, j)
    }
    (states.reverse, evidence.reverse)
  }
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

  /** A process that follows one of the models, chosen at the start with the given probabilities and kept for ever
    * (exercise 15.9 of the 3rd edition): the states of the k-th model come after those of the models before it, the
    * transition matrix is block diagonal, an evidence unknown to a model has probability 0 in its states, and the
    * filtered distribution summed over the states of each model (see [[components]]) is the posterior of the model.
    */
  def mixture[E](models: List[HiddenMarkovModel[E]], weights: List[Double]): HiddenMarkovModel[E] = {
    val offsets = models.scanLeft(0)(_ + _.numberOfStates)
    val n       = offsets.last
    val transition = models.zip(offsets).flatMap {
      case (m, o) => m.transition.map(row => Vector.fill(o)(0.0) ++ row ++ Vector.fill(n - o - row.size)(0.0))
    }
    val symbols = models.flatMap(_.sensor.keys).distinct
    val sensor = symbols.map { e =>
      e -> models.toVector.flatMap(m => m.sensor.getOrElse(e, Vector.fill(m.numberOfStates)(0.0)))
    }.toMap
    val prior = models.zip(weights).toVector.flatMap { case (m, w) => m.prior.map(_ * w) }
    HiddenMarkovModel(transition.toVector, sensor, prior)
  }

  /** The index of the model of each state of the [[mixture]] of the models. */
  def components[E](models: List[HiddenMarkovModel[E]]): Vector[Int] =
    models.zipWithIndex.toVector.flatMap { case (m, k) => Vector.fill(m.numberOfStates)(k) }
}
