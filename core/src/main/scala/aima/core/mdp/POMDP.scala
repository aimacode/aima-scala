package aima.core.mdp

/** A partially observable MDP (section 17.4) as in the POMDP value iteration of the book: states, actions (the
  * same in every state, which the agent does not know), the transition model P(s&prime; | s, a) as the list of the
  * successors with nonzero probability, the sensor model P(e | s) for each percept e, the reward R(s) of each state
  * and the discount factor &gamma;.
  *
  * @author Donato Meoli
  */
final case class POMDP[S, A, E](
    states: List[S],
    actions: List[A],
    percepts: List[E],
    transition: (S, A) => List[(S, Double)],
    sensor: (E, S) => Double,
    reward: S => Double,
    gamma: Double
)

/** A conditional plan: the empty plan [ ], or an action followed by a plan for each possible next percept. */
sealed trait ConditionalPlan[A, E]
final case class EmptyPlan[A, E]()                                              extends ConditionalPlan[A, E]
final case class PlanStep[A, E](action: A, next: Map[E, ConditionalPlan[A, E]]) extends ConditionalPlan[A, E]

/** A plan p with its utility vector &alpha;<sub>p</sub>, indexed as the states of the POMDP. */
final case class AlphaPlan[A, E](plan: ConditionalPlan[A, E], alpha: Vector[Double])
