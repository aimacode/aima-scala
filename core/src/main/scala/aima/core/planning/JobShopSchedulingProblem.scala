package aima.core.planning

/**
  * An action of a scheduling problem (section 11.1.1): its duration, the reusable resources it uses while it runs
  * and the consumable resources it consumes.
  *
  * @author Donato Meoli
  */
final case class ScheduledAction(
    name: String,
    duration: Int,
    use: Map[String, Int] = Map.empty,
    consume: Map[String, Int] = Map.empty
)

/**
  * <pre>
  * Jobs({AddEngine1 &#8826; AddWheels1 &#8826; Inspect1},
  *      {AddEngine2 &#8826; AddWheels2 &#8826; Inspect2})
  *
  * Resources(EngineHoists(1), WheelStations(1), Inspectors(2), LugNuts(500))
  *
  * Action(AddEngine1, DURATION:30,
  *      USE:EngineHoists(1))
  * Action(AddEngine2, DURATION:60,
  *      USE:EngineHoists(1))
  * Action(AddWheels1, DURATION:30,
  *      CONSUME:LugNuts(20), USE:WheelStations(1))
  * Action(AddWheels2, DURATION:15,
  *      CONSUME:LugNuts(20), USE:WheelStations(1))
  * Action(Inspect<sub>i</sub>, DURATION:10,
  *      USE:Inspectors(1))
  * </pre>
  *
  * Figure 11.1 (3rd edition; 11.13 in the 4th edition): a job-shop scheduling problem for assembling two cars, with
  * resource constraints. The notation A &#8826; B means that action A must precede action B.
  *
  * A job is a sequence of actions, each preceding the next one. The critical path method of section 11.1.2 gives
  * the earliest and latest start times of the actions, ignoring the resources; a schedule (a start time for each
  * action) is feasible when it respects both the orderings and the resources.
  *
  * @author Donato Meoli
  */
final case class JobShopSchedulingProblem(jobs: List[List[ScheduledAction]], resources: Map[String, Int]) {

  lazy val actions: List[ScheduledAction] = jobs.flatten

  /** The duration of the shortest schedule without resource constraints: that of the longest job. */
  lazy val criticalPathLength: Int = jobs.map(_.map(_.duration).sum).maxOption.getOrElse(0)

  /** The earliest start ES and the latest start LS of each action, by the critical path method. */
  lazy val criticalPath: Map[String, (Int, Int)] = jobs.flatMap { job =>
    val earliest = job.scanLeft(0)(_ + _.duration)
    val latest   = job.scanRight(criticalPathLength)((a, end) => end - a.duration)
    job.indices.map(i => job(i).name -> ((earliest(i), latest(i))))
  }.toMap

  /** The slack LS &minus; ES of each action. */
  lazy val slack: Map[String, Int] = criticalPath.map { case (name, (es, ls)) => name -> (ls - es) }

  /** The time at which every action of the schedule is done. */
  def makespan(start: Map[String, Int]): Int = actions.map(a => start(a.name) + a.duration).maxOption.getOrElse(0)

  def isFeasible(start: Map[String, Int]): Boolean = {
    def end(a: ScheduledAction): Int = start(a.name) + a.duration
    def running(a: ScheduledAction, time: Int): Boolean = start(a.name) <= time && time < end(a)

    val scheduled = actions.forall(a => start.contains(a.name) && start(a.name) >= 0)
    lazy val ordered = jobs.forall(job => job.zip(job.drop(1)).forall { case (a, b) => end(a) <= start(b.name) })
    // the use of a reusable resource can only grow when an action starts
    lazy val reusable = actions.forall { a =>
      val active = actions.filter(running(_, start(a.name)))
      resources.forall { case (r, capacity) => active.map(_.use.getOrElse(r, 0)).sum <= capacity }
    }
    lazy val consumable = resources.forall {
      case (r, capacity) => actions.map(_.consume.getOrElse(r, 0)).sum <= capacity
    }
    scheduled && ordered && reusable && consumable
  }
}

object JobShopSchedulingProblem {

  /** The problem of figure 11.1 (3rd edition; 11.13 in the 4th edition). */
  val carAssembly: JobShopSchedulingProblem = {
    def inspect(i: Int) = ScheduledAction(s"Inspect$i", 10, use = Map("Inspectors" -> 1))
    JobShopSchedulingProblem(
      jobs = List(
        List(
          ScheduledAction("AddEngine1", 30, use = Map("EngineHoists" -> 1)),
          ScheduledAction("AddWheels1", 30, use = Map("WheelStations" -> 1), consume = Map("LugNuts" -> 20)),
          inspect(1)
        ),
        List(
          ScheduledAction("AddEngine2", 60, use = Map("EngineHoists" -> 1)),
          ScheduledAction("AddWheels2", 15, use = Map("WheelStations" -> 1), consume = Map("LugNuts" -> 20)),
          inspect(2)
        )
      ),
      resources = Map("EngineHoists" -> 1, "WheelStations" -> 1, "Inspectors" -> 2, "LugNuts" -> 500)
    )
  }
}
