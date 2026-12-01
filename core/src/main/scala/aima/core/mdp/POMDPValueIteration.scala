package aima.core.mdp

import scala.annotation.tailrec
import scala.math.Ordering.Double.TotalOrdering

/**
  * <pre>
  * function POMDP-VALUE-ITERATION(pomdp, &epsilon;) returns a utility function
  *   inputs: pomdp, a POMDP with states S, actions A(s), transition model P(s&prime; | s, a),
  *             sensor model P(e | s), rewards R(s), discount &gamma;
  *           &epsilon;, the maximum error allowed in the utility of any state
  *   local variables: U, U&prime;, sets of plans p with associated utility vectors &alpha;<sub>p</sub>
  *
  *   U&prime; &larr; a set containing just the empty plan [ ], with &alpha;<sub>[ ]</sub>(s) = R(s)
  *   repeat
  *     U &larr; U&prime;
  *     U&prime; &larr; the set of all plans consisting of an action and, for each possible next percept,
  *       a plan in U with utility vectors computed according to Equation (??)
  *     U&prime; &larr; REMOVE-DOMINATED-PLANS(U&prime;)
  *   until MAX-DIFFERENCE(U, U&prime;) &le; &epsilon;(1 &minus; &gamma;)/&gamma;
  *   return U
  * </pre>
  *
  * Figure 17.9 (3rd edition; 17.16 in the 4th edition).
  *
  * The utility function is the set of undominated plans: the utility of a belief state b is the maximum of
  * &alpha;<sub>p</sub> &middot; b over them ([[utility]]). Equation (??) gives the utility vector of the plan made
  * of the action a and of the plan p<sub>e</sub> for each percept e:
  *
  * &alpha;<sub>p</sub>(s) = R(s) + &gamma; &sum;<sub>s&prime;</sub> P(s&prime; | s, a) &sum;<sub>e</sub>
  * P(e | s&prime;) &alpha;<sub>p<sub>e</sub></sub>(s&prime;).
  *
  * REMOVE-DOMINATED-PLANS and MAX-DIFFERENCE, which the book implements as linear programs, are
  * computed on the belief states whose probabilities are multiples of 1/resolution ([[beliefGrid]]): a plan is
  * kept if it is the best one for at least one of them. This works for any number of states, but the grid has
  * C(resolution + n &minus; 1, n &minus; 1) points for n states. With &gamma; = 1 the iteration stops when
  * MAX-DIFFERENCE &le; &epsilon;, and the result is the last U&prime;, the most accurate one.
  *
  * @author Donato Meoli
  */
object POMDPValueIteration {

  def apply[S, A, E](pomdp: POMDP[S, A, E], epsilon: Double, resolution: Int = 100): List[AlphaPlan[A, E]] = {
    val threshold = if (pomdp.gamma < 1.0) epsilon * (1.0 - pomdp.gamma) / pomdp.gamma else epsilon
    val grid      = beliefGrid(pomdp.states.size, resolution)

    @tailrec def loop(u: List[AlphaPlan[A, E]]): List[AlphaPlan[A, E]] = {
      val uPrime = removeDominatedPlans(nextPlans(pomdp, u), grid)
      if (maxDifference(u, uPrime, grid) <= threshold) uPrime else loop(uPrime)
    }

    loop(List(emptyPlan(pomdp)))
  }

  /** The empty plan [ ], with &alpha;<sub>[ ]</sub>(s) = R(s). */
  def emptyPlan[S, A, E](pomdp: POMDP[S, A, E]): AlphaPlan[A, E] =
    AlphaPlan(EmptyPlan[A, E](), pomdp.states.toVector.map(pomdp.reward))

  /** All the plans made of an action and, for each percept, a plan of u, with their utility vectors. */
  def nextPlans[S, A, E](pomdp: POMDP[S, A, E], u: List[AlphaPlan[A, E]]): List[AlphaPlan[A, E]] = {
    val states  = pomdp.states.toVector
    val index   = states.zipWithIndex.toMap
    val rewards = states.map(pomdp.reward)
    // sensor(j)(k) = P(k-th percept | j-th state)
    val sensor = states.map(s => pomdp.percepts.map(e => pomdp.sensor(e, s)).toVector)
    // a plan of u for each percept, in the order of the percepts
    val choices = pomdp.percepts.foldRight(List(List.empty[AlphaPlan[A, E]])) { (_, rest) =>
      for {
        p <- u
        r <- rest
      } yield p :: r
    }
    for {
      a <- pomdp.actions
      transitions = states.map(s => pomdp.transition(s, a).map { case (sPrime, p) => (index(sPrime), p) })
      choice <- choices
    } yield {
      val future = states.indices.toVector.map { j =>
        choice.zipWithIndex.map { case (plan, k) => sensor(j)(k) * plan.alpha(j) }.sum
      }
      val alpha = states.indices.toVector.map { i =>
        rewards(i) + pomdp.gamma * transitions(i).map { case (j, p) => p * future(j) }.sum
      }
      AlphaPlan(PlanStep(a, pomdp.percepts.zip(choice.map(_.plan)).toMap), alpha)
    }
  }

  /** The plans that are the best plan of at least one belief state of the grid, in their order. */
  def removeDominatedPlans[A, E](plans: List[AlphaPlan[A, E]], grid: List[Vector[Double]]): List[AlphaPlan[A, E]] = {
    val vector = plans.toVector
    val keep   = grid.map(b => vector.indices.maxBy(i => dot(vector(i).alpha, b))).toSet
    vector.indices.filter(keep).map(vector).toList
  }

  /** The maximum difference between the utilities that u and uPrime give to the belief states of the grid. */
  def maxDifference[A, E](u: List[AlphaPlan[A, E]], uPrime: List[AlphaPlan[A, E]], grid: List[Vector[Double]]): Double =
    grid.map(b => math.abs(utility(u, b) - utility(uPrime, b))).max

  /** The utility of the belief state b, the maximum of &alpha;<sub>p</sub> &middot; b over the plans of u. */
  def utility[A, E](u: List[AlphaPlan[A, E]], b: Vector[Double]): Double = u.map(p => dot(p.alpha, b)).max

  /** The belief states over n states whose probabilities are multiples of 1/resolution. */
  def beliefGrid(n: Int, resolution: Int): List[Vector[Double]] = {
    def compositions(m: Int, total: Int): List[List[Int]] =
      if (m == 1) List(List(total))
      else (0 to total).toList.flatMap(k => compositions(m - 1, total - k).map(k :: _))
    compositions(n, resolution).map(_.map(_.toDouble / resolution).toVector)
  }

  private def dot(a: Vector[Double], b: Vector[Double]): Double = a.zip(b).map { case (x, y) => x * y }.sum
}
