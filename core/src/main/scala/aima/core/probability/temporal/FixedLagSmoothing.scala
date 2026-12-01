package aima.core.probability.temporal

import scala.collection.immutable.Queue

/**
  * <pre>
  * function FIXED-LAG-SMOOTHING(e<sub>t</sub>, hmm, d) returns a distribution over X<sub>t&minus;d</sub>
  *   inputs: e<sub>t</sub>, the current evidence for time step t
  *           hmm, a hidden Markov model with S &times; S transition matrix T
  *           d, the length of the lag for smoothing
  *   persistent: t, the current time, initially 1
  *               f, the forward message P(X<sub>t</sub> | e<sub>1:t</sub>), initially hmm.PRIOR
  *               B, the d-step backward transformation matrix, initially the identity matrix
  *               e<sub>t&minus;d:t</sub>, double-ended list of evidence from t &minus; d to t, initially empty
  *   local variables: O<sub>t&minus;d</sub>, O<sub>t</sub>, diagonal matrices containing the sensor model information
  *
  *   add e<sub>t</sub> to the end of e<sub>t&minus;d:t</sub>
  *   O<sub>t</sub> &larr; diagonal matrix containing P(e<sub>t</sub> | X<sub>t</sub>)
  *   if t &gt; d then
  *     f &larr; FORWARD(f, e<sub>t&minus;d</sub>)
  *     remove e<sub>t&minus;d&minus;1</sub> from the beginning of e<sub>t&minus;d:t</sub>
  *     O<sub>t&minus;d</sub> &larr; diagonal matrix containing P(e<sub>t&minus;d</sub> | X<sub>t&minus;d</sub>)
  *     B &larr; O<sub>t&minus;d</sub><sup>&minus;1</sup>T<sup>&minus;1</sup>BTO<sub>t</sub>
  *   else B &larr; BTO<sub>t</sub>
  *   t &larr; t + 1
  *   if t &gt; d + 1 then return NORMALIZE(f &times; B1) else return null
  * </pre>
  *
  * Figure 15.6 (3rd edition; 14.6 in the 4th edition).
  *
  * The persistent variables are the fields of this immutable state, and [[step]] returns the next state with the
  * smoothed estimate P(X<sub>t&minus;d</sub> | e<sub>1:t</sub>), or None for the first d steps. The evidence that
  * the forward message absorbs and that leaves the list at time t is e<sub>t&minus;d</sub>, the head of the list
  * e<sub>t&minus;d:t</sub>: then f becomes f<sub>1:t&minus;d</sub> and B becomes B<sub>t&minus;d+1:t</sub>, the
  * product of the T O<sub>i</sub> for i from t &minus; d + 1 to t (the 3rd edition writes FORWARD(f, e<sub>t</sub>),
  * which is corrected in the 4th). T and the O<sub>i</sub> must be invertible.
  *
  * @author Donato Meoli
  */
final case class FixedLagSmoothing[E](
    hmm: HiddenMarkovModel[E],
    d: Int,
    t: Int,
    f: Vector[Double],
    b: Vector[Vector[Double]],
    evidence: Queue[E]
) {
  import Matrix._

  def step(et: E): (FixedLagSmoothing[E], Option[Vector[Double]]) = {
    val withEt = evidence.enqueue(et)
    val tOt    = multiply(hmm.transition, hmm.observation(et))
    val next =
      if (t > d) {
        val (etd, rest) = withEt.dequeue
        val otdInverse  = diagonal(hmm.sensor(etd).map(1.0 / _))
        copy(
          t = t + 1,
          f = hmm.forward(f, etd),
          b = multiply(multiply(otdInverse, inverse(hmm.transition)), multiply(b, tOt)),
          evidence = rest
        )
      } else copy(t = t + 1, b = multiply(b, tOt), evidence = withEt)
    val ones = Vector.fill(hmm.numberOfStates)(1.0)
    (next, if (next.t > d + 1) Some(normalize(pointwise(next.f, times(next.b, ones)))) else None)
  }
}

object FixedLagSmoothing {

  /** The initial state: t = 1, f = the prior of hmm, B = the identity matrix and no evidence. */
  def apply[E](hmm: HiddenMarkovModel[E], d: Int): FixedLagSmoothing[E] =
    FixedLagSmoothing(hmm, d, 1, hmm.prior, Matrix.identity(hmm.numberOfStates), Queue.empty[E])
}
