package aima.core.agent

/**
  * @author Shawn Garner
  * @author Damien Favre
  */
trait Environment[ENVIRONMENT, PERCEPT, ACTION] {
  def addAgent(agent: Agent[ENVIRONMENT, PERCEPT, ACTION]): ENVIRONMENT
  def removeAgent(agent: Agent[ENVIRONMENT, PERCEPT, ACTION]): ENVIRONMENT
}
