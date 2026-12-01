package aima.core.probability.temporal

import scala.math.Ordering.Double.TotalOrdering

/** The Viterbi algorithm: the most likely sequence of states x<sub>1</sub>, ..., x<sub>t</sub> given the evidence
  * e<sub>1:t</sub>, by the recursion of equation 15.11 (3rd edition; 14.11 in the 4th edition) on the messages
  *
  * m<sub>1:t+1</sub> = P(e<sub>t+1</sub> | X<sub>t+1</sub>) max<sub>x<sub>t</sub></sub>
  * (P(X<sub>t+1</sub> | x<sub>t</sub>) m<sub>1:t</sub>(x<sub>t</sub>)),
  *
  * starting from m<sub>1:1</sub> = P(X<sub>1</sub> | e<sub>1</sub>), the filtered estimate (section 15.2.3 of the
  * 3rd edition; 14.2.3 in the 4th edition). The algorithm stores, for each state at each step, the best predecessor
  * and follows these pointers back from the most likely final state.
  *
  * The result is the most likely path, as states of the hidden Markov model, and the message m<sub>1:i</sub> of
  * each state of the path, as in `viterbi` of aima-python.
  *
  * @author Donato Meoli
  */
object Viterbi {

  def apply[E](ev: List[E], hmm: HiddenMarkovModel[E]): (List[Int], List[Double]) = ev match {
    case Nil => (Nil, Nil)
    case e1 :: rest =>
      val n  = hmm.numberOfStates
      val m1 = hmm.forward(hmm.prior, e1)
      // the messages m(1:t), ..., m(1:1), and the best predecessors of the states at the steps t, ..., 2
      val (_, messages, pointers) = rest.foldLeft((m1, List(m1), List.empty[Vector[Int]])) {
        case ((m, ms, ps), e) =>
          val best = Vector.tabulate(n)(j => (0 until n).maxBy(i => hmm.transition(i)(j) * m(i)))
          val next = Vector.tabulate(n)(j => hmm.sensor(e)(j) * hmm.transition(best(j))(j) * m(best(j)))
          (next, next :: ms, best :: ps)
      }
      val last = messages.head.indices.maxBy(messages.head)
      val path = pointers.foldLeft(List(last))((p, best) => best(p.head) :: p)
      (path, messages.reverse.zip(path).map { case (m, x) => m(x) })
  }
}
