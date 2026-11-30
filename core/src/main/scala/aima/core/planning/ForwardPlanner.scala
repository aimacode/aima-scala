package aima.core.planning

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/**
  * Forward (progression) state-space search for planning (section 10.2.1): a breadth-first graph search from the
  * initial state through the applicable ground actions, so the plan it returns is a shortest one.
  *
  * @author Donato Meoli
  */
object ForwardPlanner {

  def apply(problem: PlanningProblem): Option[List[Action]] = {
    val actions = problem.groundActions

    @tailrec def bfs(frontier: Queue[(State, List[Action])], reached: Set[State]): Option[List[Action]] =
      frontier.dequeueOption match {
        case None => None
        case Some(((s, plan), rest)) =>
          if (problem.isGoal(s)) Some(plan.reverse)
          else {
            val children = actions
              .filter(_.isApplicable(s))
              .map(a => (a.result(s), a :: plan))
              .filterNot { case (child, _) => reached.contains(child) }
              .distinctBy(_._1)
            bfs(rest.enqueueAll(children), reached ++ children.map(_._1))
          }
      }

    bfs(Queue((problem.initial, List.empty[Action])), Set(problem.initial))
  }
}
