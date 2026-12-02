package aima.core.agent

import scala.annotation.tailrec

/**
  * One time step of a simulation: what the agent perceived and did (one call of [[Agent.run]]), and the environment
  * its actions left.
  */
final case class TimeStep[ENVIRONMENT, PERCEPT, ACTION](
    summary: AgentRunSummary[PERCEPT, ACTION],
    environment: ENVIRONMENT
)

/**
  * The history of an environment while an agent acts in it: the initial environment and the time steps that follow.
  */
final case class EnvironmentHistory[ENVIRONMENT, PERCEPT, ACTION](
    initial: ENVIRONMENT,
    steps: List[TimeStep[ENVIRONMENT, PERCEPT, ACTION]]
) {
  def states: List[ENVIRONMENT] = initial :: steps.map(_.environment)
}

/**
  * The P of PEAS (section 2.2.1 and 2.3.1 of the 4th edition, section 2.2 and 2.3.1 of the 3rd): a performance
  * measure evaluates a sequence of environment states, i.e., the consequences of the agent's behavior, not the
  * agent's opinion of it. The history also carries the actions of every step, so that a measure can charge their
  * cost (e.g., the energy spent to move).
  */
trait PerformanceMeasure[ENVIRONMENT, PERCEPT, ACTION] {
  def apply(history: EnvironmentHistory[ENVIRONMENT, PERCEPT, ACTION]): Double
}

/**
  * An environment simulator (section 2.2.1 and 2.3 of the 4th edition), as aima-python's test_agent and
  * compare_agents: it places an agent in an environment, runs it for a number of time steps and scores the
  * resulting history with a performance measure. Since an agent is judged on a class of environments rather than on
  * a single one, it is run in each environment of a list and its score is the average; agents are compared on the
  * same list.
  *
  * An environment is given as a function that places a new agent in it, so that the agent's location is part of
  * the configuration and every agent starts from the same one. As aima-python's Environment.run, which stops
  * when is_done() holds, the simulation ends before the given number of steps if the environment reaches a
  * terminal state (e.g., the agent died or climbed out of the wumpus cave); by default no state is terminal.
  *
  * @author Donato Meoli
  */
object EnvironmentSimulator {

  /** Runs the agent in the environment for the given number of time steps, or until the environment is in a
    * terminal state, and returns the history.
    */
  def simulate[ENVIRONMENT, PERCEPT, ACTION](
      agent: Agent[ENVIRONMENT, PERCEPT, ACTION],
      environment: ENVIRONMENT,
      steps: Int,
      isTerminal: ENVIRONMENT => Boolean = (_: ENVIRONMENT) => false
  ): EnvironmentHistory[ENVIRONMENT, PERCEPT, ACTION] = {
    @tailrec def loop(
        current: ENVIRONMENT,
        left: Int,
        acc: List[TimeStep[ENVIRONMENT, PERCEPT, ACTION]]
    ): List[TimeStep[ENVIRONMENT, PERCEPT, ACTION]] =
      if (left <= 0 || isTerminal(current)) acc.reverse
      else {
        val (next, summary) = agent.run(current)
        loop(next, left - 1, TimeStep(summary, next) :: acc)
      }
    EnvironmentHistory(environment, loop(environment, steps, Nil))
  }

  /**
    * Returns the average performance of a new agent (one per environment, since an agent program may keep a state)
    * run for the given number of time steps in each of the environments.
    */
  def testAgent[ENVIRONMENT, PERCEPT, ACTION](
      agentFactory: () => Agent[ENVIRONMENT, PERCEPT, ACTION],
      environments: List[Agent[ENVIRONMENT, PERCEPT, ACTION] => ENVIRONMENT],
      steps: Int,
      performanceMeasure: PerformanceMeasure[ENVIRONMENT, PERCEPT, ACTION],
      isTerminal: ENVIRONMENT => Boolean = (_: ENVIRONMENT) => false
  ): Double = {
    require(environments.nonEmpty, "at least one environment is needed")
    val scores = environments.map { place =>
      val agent = agentFactory()
      performanceMeasure(simulate(agent, place(agent), steps, isTerminal))
    }
    scores.sum / scores.size
  }

  /** Returns the average performance of each agent on the same environments, in the order of the factories. */
  def compareAgents[ENVIRONMENT, PERCEPT, ACTION](
      agentFactories: List[() => Agent[ENVIRONMENT, PERCEPT, ACTION]],
      environments: List[Agent[ENVIRONMENT, PERCEPT, ACTION] => ENVIRONMENT],
      steps: Int,
      performanceMeasure: PerformanceMeasure[ENVIRONMENT, PERCEPT, ACTION],
      isTerminal: ENVIRONMENT => Boolean = (_: ENVIRONMENT) => false
  ): List[Double] =
    agentFactories.map(testAgent(_, environments, steps, performanceMeasure, isTerminal))
}
