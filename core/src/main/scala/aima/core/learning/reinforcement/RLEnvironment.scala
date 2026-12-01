package aima.core.learning.reinforcement

import aima.core.agent.StatelessAgent

import scala.annotation.tailrec
import scala.util.Random

/**
 * The percept of a reinforcement learning agent: the current state and the reward signal.
 *
 * @author Donato Meoli
 */
final case class StateReward[S](state: S, reward: Double)

/** A minimal fully observable stochastic environment for the reinforcement learning agents, standing in for a
  * Markov decision process: the states, the initial state, the actions available in each state (none in a
  * terminal state), the outcomes of an action with their probabilities, and the reward of each state. The agents
  * do not see the transition model, they only receive the percepts of the trials run here.
  *
  * As in the 3rd edition, the reward belongs to the state the agent is in: the percept of a state carries its
  * reward, and the utility of a terminal state is its reward.
  */
final case class RLEnvironment[S, A](
    states: List[S],
    initialState: S,
    actions: S => List[A],
    transition: (S, A) => List[(S, Double)],
    reward: S => Double,
    isTerminal: S => Boolean
) {

  /** An outcome of the action in the state, drawn according to the transition model. */
  def sample(s: S, a: A, random: Random): S = {
    val x = random.nextDouble()

    @tailrec def pick(outcomes: List[(S, Double)], cumulative: Double): S = outcomes match {
      case Nil                                                    => s
      case (t, p) :: rest if rest.isEmpty || x < cumulative + p => t
      case (_, p) :: rest                                         => pick(rest, cumulative + p)
    }

    pick(transition(s, a), 0.0)
  }

  /** Runs a trial from the initial state until the agent returns no action (in a terminal state, for the agents
    * here) or the steps run out, and returns the final state of the agent.
    */
  def runTrial[AS](
      agent: StatelessAgent[StateReward[S], Option[A], AS],
      agentState: AS,
      random: Random,
      maxSteps: Int = 1000
  ): AS = {
    @tailrec def loop(s: S, current: AS, steps: Int): AS = {
      val (action, next) = agent.agentFunction(StateReward(s, reward(s)), current)
      action match {
        case Some(a) if steps < maxSteps => loop(sample(s, a, random), next, steps + 1)
        case _                           => next
      }
    }

    loop(initialState, agentState, 0)
  }

  /** Runs the given number of trials, one after the other, and returns the final state of the agent. */
  def runTrials[AS](agent: StatelessAgent[StateReward[S], Option[A], AS], agentState: AS, trials: Int, random: Random)
      : AS =
    (1 to trials).foldLeft(agentState)((current, _) => runTrial(agent, current, random))
}
