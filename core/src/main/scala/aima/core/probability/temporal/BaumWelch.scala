package aima.core.probability.temporal

/** The Baum-Welch algorithm, the instance of EM that learns the transition model, the sensor model and the prior of
  * a hidden Markov model from a sequence of observations e<sub>1:T</sub>, starting from the guess of the given model.
  *
  * Section 20.3.3 (3rd edition; 20.3.3 in the 4th edition), after `baum_welch` of aima-python.
  *
  * Each iteration runs forward-backward to compute (E-step) the smoothed marginals &gamma;<sub>t</sub>(i) =
  * P(X<sub>t</sub> = i | e<sub>1:T</sub>) for t = 0, ..., T and &xi;<sub>t</sub>(i, j) = P(X<sub>t</sub> = i,
  * X<sub>t+1</sub> = j | e<sub>1:T</sub>) for t = 0, ..., T &minus; 1, and re-estimates (M-step) each parameter as a
  * normalized expected count: P(X<sub>0</sub> = i) = &gamma;<sub>0</sub>(i), T(i, j) =
  * &sum;<sub>t</sub> &xi;<sub>t</sub>(i, j) / &sum;<sub>t&lt;T</sub> &gamma;<sub>t</sub>(i) and P(e | i) =
  * &sum;<sub>t &ge; 1, e<sub>t</sub> = e</sub> &gamma;<sub>t</sub>(i) / &sum;<sub>t &ge; 1</sub>
  * &gamma;<sub>t</sub>(i). As in the models of this package, the prior is the distribution of X<sub>0</sub> and the
  * first observation is that of X<sub>1</sub>. Every observation must be a key of the sensor model, whose keys the
  * learned model keeps. EM never decreases the likelihood of the observations ([[logLikelihood]]). Without
  * observations there are no expected counts to re-estimate from (the transition model would be 0 / 0), and the
  * model is returned as it is.
  *
  * @author Donato Meoli
  */
object BaumWelch {
  import Matrix._

  def apply[E](hmm: HiddenMarkovModel[E], observations: List[E], iterations: Int): HiddenMarkovModel[E] =
    (1 to iterations).foldLeft(hmm)((model, _) => iterate(model, observations))

  /** One iteration of EM. */
  def iterate[E](hmm: HiddenMarkovModel[E], observations: List[E]): HiddenMarkovModel[E] =
    if (observations.isEmpty) hmm else reestimate(hmm, observations)

  private def reestimate[E](hmm: HiddenMarkovModel[E], observations: List[E]): HiddenMarkovModel[E] = {
    val n = hmm.numberOfStates
    // the forward messages f(0), ..., f(T) and the normalized backward messages b(0), ..., b(T)
    val f = observations.scanLeft(hmm.prior)(hmm.forward).toVector
    val b = observations
      .scanRight(Vector.fill(n)(1.0))((e, next) => normalize(hmm.backward(next, e)))
      .toVector
    val gamma = f.zip(b).map { case (ft, bt) => normalize(pointwise(ft, bt)) }
    val evidence = observations.toVector
    val xi = evidence.indices.map { t =>
      val o = hmm.sensor(evidence(t))
      val unnormalized =
        Vector.tabulate(n, n)((i, j) => f(t)(i) * hmm.transition(i)(j) * o(j) * b(t + 1)(j))
      val total = unnormalized.map(_.sum).sum
      unnormalized.map(_.map(_ / total))
    }
    val fromState = Vector.tabulate(n)(i => gamma.init.map(_(i)).sum)
    val transition = Vector.tabulate(n, n)((i, j) => xi.map(_(i)(j)).sum / fromState(i))
    val observed   = gamma.tail
    val inState    = Vector.tabulate(n)(i => observed.map(_(i)).sum)
    val sensor = hmm.sensor.keys.map { e =>
      e -> Vector.tabulate(n) { i =>
        evidence.zip(observed).collect { case (et, g) if et == e => g(i) }.sum / inState(i)
      }
    }.toMap
    HiddenMarkovModel(transition, sensor, gamma.head)
  }

  /** The log likelihood log P(e<sub>1:T</sub>) of the observations, the sum of the logarithms of the normalizing
    * constants of the forward messages.
    */
  def logLikelihood[E](hmm: HiddenMarkovModel[E], observations: List[E]): Double =
    observations
      .foldLeft((hmm.prior, 0.0)) {
        case ((f, ll), e) =>
          val unnormalized = pointwise(hmm.sensor(e), times(hmm.transition.transpose, f))
          val total        = unnormalized.sum
          (unnormalized.map(_ / total), ll + math.log(total))
      }
      ._2
}
