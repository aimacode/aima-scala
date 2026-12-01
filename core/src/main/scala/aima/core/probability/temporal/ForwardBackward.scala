package aima.core.probability.temporal

/**
  * <pre>
  * function FORWARD-BACKWARD(ev, prior) returns a vector of probability distributions
  *   inputs: ev, a vector of evidence values for steps 1, &hellip;, t
  *           prior, the prior distribution on the initial state, P(X<sub>0</sub>)
  *   local variables: fv, a vector of forward messages for steps 0, &hellip;, t
  *                    b, a representation of the backward message, initially all 1s
  *                    sv, a vector of smoothed estimates for steps 1, &hellip;, t
  *
  *   fv[0] &larr; prior
  *   for i = 1 to t do
  *     fv[i] &larr; FORWARD(fv[i &minus; 1], ev[i])
  *   for i = t down to 1 do
  *     sv[i] &larr; NORMALIZE(fv[i] &times; b)
  *     b &larr; BACKWARD(b, ev[i])
  *   return sv
  * </pre>
  *
  * Figure 15.4 (3rd edition; 14.4 in the 4th edition).
  *
  * The prior and the FORWARD and BACKWARD operators are those of the hidden Markov model; the result has the
  * smoothed estimates for steps 1, ..., t in this order.
  *
  * @author Donato Meoli
  */
object ForwardBackward {

  def apply[E](ev: List[E], hmm: HiddenMarkovModel[E]): List[Vector[Double]] = {
    val fv   = ev.scanLeft(hmm.prior)(hmm.forward)
    val ones = Vector.fill(hmm.numberOfStates)(1.0)
    fv.tail
      .zip(ev)
      .foldRight((List.empty[Vector[Double]], ones)) {
        case ((f, e), (sv, b)) => (Matrix.normalize(Matrix.pointwise(f, b)) :: sv, hmm.backward(b, e))
      }
      ._1
  }
}
