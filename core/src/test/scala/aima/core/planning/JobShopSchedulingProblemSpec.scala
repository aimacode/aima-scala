package aima.core.planning

import org.specs2.mutable.Specification

/**
  * @author Donato Meoli
  */
class JobShopSchedulingProblemSpec extends Specification {
  import JobShopSchedulingProblem.carAssembly

  "the job-shop scheduling problem of figure 11.1" should {
    "have the earliest and latest start times of the critical path method (section 11.1.2)" in {
      carAssembly.criticalPath must_== Map(
        "AddEngine1" -> ((0, 15)),
        "AddWheels1" -> ((30, 45)),
        "Inspect1"   -> ((60, 75)),
        "AddEngine2" -> ((0, 0)),
        "AddWheels2" -> ((60, 60)),
        "Inspect2"   -> ((75, 75))
      )
    }
    "take 85 minutes along its critical path, the job of the second car, which has no slack" in {
      (carAssembly.criticalPathLength, List("AddEngine2", "AddWheels2", "Inspect2").map(carAssembly.slack)) must_==
        ((85, List(0, 0, 0)))
    }
    "not let the two engines be added at once with a single engine hoist" in {
      val earliest = carAssembly.criticalPath.map { case (name, (es, _)) => name -> es }
      carAssembly.isFeasible(earliest) must beFalse
    }
    "accept the 115-minute schedule of section 11.1.2, which respects the resources" in {
      val schedule = Map(
        "AddEngine1" -> 0,
        "AddWheels1" -> 30,
        "Inspect1"   -> 60,
        "AddEngine2" -> 30,
        "AddWheels2" -> 90,
        "Inspect2"   -> 105
      )
      (carAssembly.isFeasible(schedule), carAssembly.makespan(schedule)) must_== ((true, 115))
    }
    "reject a schedule that breaks the order of a job" in {
      val schedule = Map(
        "AddEngine1" -> 0,
        "AddWheels1" -> 20,
        "Inspect1"   -> 60,
        "AddEngine2" -> 30,
        "AddWheels2" -> 90,
        "Inspect2"   -> 105
      )
      carAssembly.isFeasible(schedule) must beFalse
    }
  }
}
