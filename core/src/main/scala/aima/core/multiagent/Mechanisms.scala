package aima.core.multiagent

/** Mechanisms for collective decisions (section 18.4 of the 4th edition), after aima-python's game_theory.py: the
  * Vickrey auction, the contract net protocol and the alternating offers bargaining.
  *
  * @author Donato Meoli
  */
object Mechanisms {

  /** The sealed-bid second-price (Vickrey) auction of section 18.4.2: the highest bidder wins (the first one on ties)
    * and pays the second highest bid, or its own bid if it is the only bidder. Bidding the true value is a dominant
    * strategy. With no bids there is no sale, and the result is None.
    */
  def vickreyAuction[B](bids: List[(B, Double)]): Option[(B, Double)] =
    bids.reduceLeftOption((best, bid) => if (bid._2 > best._2) bid else best).map { winner =>
      val price = bids.diff(List(winner)).map(_._2).reduceOption((p, q) => math.max(p, q)).getOrElse(winner._2)
      (winner._1, price)
    }

  /** The contract net protocol of section 18.4.1: for each task, the manager announces it, each agent bids through
    * bid(agent, task) (None if it cannot or will not do the task), and the task is awarded to the agent with the best
    * bid, the least one in the given ordering (the lowest cost by default; the reverse ordering gives the highest
    * value). A task with no bids is not awarded.
    */
  def contractNet[T, A](
      tasks: List[T],
      agents: List[A],
      bid: (A, T) => Option[Double],
      ordering: Ordering[Double] = Ordering.Double.TotalOrdering
  ): Map[T, Option[(A, Double)]] =
    tasks.map { task =>
      val bids = agents.flatMap(agent => bid(agent, task).map(b => (agent, b)))
      (task, if (bids.isEmpty) None else Some(bids.minBy(_._2)(ordering)))
    }.toMap

  /** Rubinstein's alternating offers bargaining of section 18.4.4, for a pie of size 1 and the discount factors
    * &gamma;<sub>A</sub> and &gamma;<sub>B</sub> in [0, 1): in the subgame-perfect equilibrium the agent A, who
    * offers first, keeps (1 &minus; &gamma;<sub>B</sub>) / (1 &minus; &gamma;<sub>A</sub> &gamma;<sub>B</sub>) and B
    * gets the rest. The result is the pair of shares of A and B.
    */
  def alternatingOffersBargaining(discountA: Double, discountB: Double): (Double, Double) = {
    val shareA = (1.0 - discountB) / (1.0 - discountA * discountB)
    (shareA, 1.0 - shareA)
  }
}
