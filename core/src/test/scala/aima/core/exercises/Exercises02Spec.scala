package aima.core.exercises

import aima.core.agent.{Actuator, Agent, AgentProgram, EnvironmentSimulator, Sensor}
import aima.core.environment.vacuum._
import org.specs2.mutable.Specification

import scala.util.Random

/**
 * Tests of the exercises of chapter 2 (Intelligent Agents) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises02Spec extends Specification {
  import VacuumEnvironments.configuration

  def vacuumAgent(
      program: AgentProgram[VacuumPercept, VacuumAction]
  ): Agent[VacuumEnvironment, VacuumPercept, VacuumAction] =
    new Agent[VacuumEnvironment, VacuumPercept, VacuumAction] {
      val agentProgram = program
      val actuators =
        List[Actuator[VacuumEnvironment, VacuumAction]](new SuckerActuator(this), new MoveActuator(this))
      lazy val sensors = List[Sensor[VacuumEnvironment, VacuumPercept]](
        new DirtSensor(this),
        new AgentLocationSensor(this)
      )
    }

  val reflexAgent: () => Agent[VacuumEnvironment, VacuumPercept, VacuumAction] =
    () => vacuumAgent(new SimpleReflexVacuumAgentProgram)

  val dirtStatuses: List[Vector[DirtPercept]] = for {
    a <- List[DirtPercept](CleanPercept, DirtyPercept)
    b <- List[DirtPercept](CleanPercept, DirtyPercept)
  } yield Vector(a, b)

  val allConfigurations: List[VacuumEnvironments.Placement] = for {
    dirt     <- dirtStatuses
    location <- List(0, 1)
  } yield configuration(dirt, location)

  /** The score recomputed from the states of the history: one point per clean square after each step. */
  def recomputedScore(agent: Agent[VacuumEnvironment, VacuumPercept, VacuumAction], place: VacuumEnvironments.Placement, steps: Int): (Double, VacuumEnvironment) = {
    val history = EnvironmentSimulator.simulate(agent, place(agent), steps)
    val score   = history.states.drop(1).map(VacuumPerformanceMeasure.cleanSquares).sum.toDouble
    (score, history.states.last)
  }

  // 2-Intelligent-Agent/ex_11
  "ch02_ex11: the simulator scores a run with the clean squares of every step of its history" in {
    val steps = 7
    allConfigurations.forall { place =>
      val (score, _) = recomputedScore(reflexAgent(), place, steps)
      EnvironmentSimulator.testAgent(reflexAgent, List(place), steps, new VacuumPerformanceMeasure) == score
    } must beTrue
  }

  // 2-Intelligent-Agent/ex_12
  "ch02_ex12: the reflex agent cleans every one of the 8 configurations, with the average score recomputed" in {
    val steps = 10
    val runs  = allConfigurations.map(place => recomputedScore(reflexAgent(), place, steps))
    runs.forall { case (_, last) => last.isClean() } must beTrue
    val average = runs.map(_._1).sum / runs.size
    EnvironmentSimulator.testAgent(reflexAgent, allConfigurations, steps, new VacuumPerformanceMeasure) must
      beCloseTo(average, 1e-9)
  }

  import Exercises02Models._

  // 2-Intelligent-Agent/ex_2
  "ch02_ex2: in the two-square world the reflex agent scores the best of all action sequences" in {
    val steps = 5
    twoSquareConfigurations.forall { config =>
      val sequences = (0 until math.pow(4, steps.toDouble).toInt).map { code =>
        (0 until steps).map(i => twoSquareActions((code / math.pow(4, i.toDouble).toInt) % 4)).toList
      }
      val best = sequences.map(seq => scoreOf(config, seq, 0)).max
      runTwoSquare(reflexTwoSquare, config, steps, 0)._1 == best
    } must beTrue
  }

  // 2-Intelligent-Agent/ex_13
  "ch02_ex13: with a move penalty the model-based agent stops once both squares are clean and does better" in {
    val steps = 20
    twoSquareConfigurations.forall { config =>
      val (modelScore, actions) = runTwoSquare(new ModelBasedTwoSquare, config, steps, 1)
      val (reflexScore, _)      = runTwoSquare(reflexTwoSquare, config, steps, 1)
      val stop                  = actions.indexOf("NoOp")
      modelScore >= reflexScore && stop >= 1 && stop < 4 && actions.drop(stop).forall(_ == "NoOp")
    } must beTrue
    runTwoSquare(reflexTwoSquare, (0, false, false), steps, 1)._1 must beLessThan(2 * steps - 5)
  }

  // 2-Intelligent-Agent/ex_14
  "ch02_ex14: a randomized reflex agent cleans unknown rooms, while a deterministic one loops along the walls" in {
    val layouts = List(
      (6, Set.empty[(Int, Int)], List((2, 2), (3, 3), (4, 1))),
      (7, Set((3, 2), (3, 3)), List((2, 3), (4, 3), (5, 5), (2, 5)))
    )
    layouts.forall {
      case (size, obstacles, dirt) =>
        val random  = new Random(14L)
        val cleaner = new Room(size, obstacles, dirt.toSet)
        var t       = 0
        while (t < 5000 && cleaner.dirt.nonEmpty) { cleaner.step(randomizedReflex(random)); t += 1 }
        val looping = new Room(size, obstacles, dirt.toSet)
        val seen    = (1 to 500).map { _ => looping.step(deterministicReflex); looping.position }.toSet
        cleaner.dirt.isEmpty && looping.dirt.nonEmpty && !seen.contains(dirt.head)
    } must beTrue
  }

  // 2-Intelligent-Agent/ex_15
  "ch02_ex15: an agent that perceives only bumps visits every reachable square" in {
    val room      = new Room(7, Set((3, 2), (3, 3), (2, 4)), Set.empty)
    val reachable = room.reachable
    reachable.size must beEqualTo(25 - 3)
    val random  = new Random(15L)
    val visited = scala.collection.mutable.Set(room.position)
    var t       = 0
    while (t < 3000 && visited.size < reachable.size) {
      room.step { case (_, bump) => if (bump) turn(random) else randomizedReflex(random)((false, false)) }
      visited += room.position
      t += 1
    }
    visited.toSet must beEqualTo(reachable)
  }
}

/** The models of the vacuum worlds of the exercises of chapter 2, as small simulations. */
object Exercises02Models {

  /** The two-square world: the location of the agent (0 is A) and whether A and B are dirty. */
  type TwoSquare = (Int, Boolean, Boolean)

  val twoSquareActions: Vector[String] = Vector("Left", "Right", "Suck", "NoOp")

  val twoSquareConfigurations: List[TwoSquare] =
    for { at <- List(0, 1); a <- List(false, true); b <- List(false, true) } yield (at, a, b)

  def next(state: TwoSquare, action: String): TwoSquare = {
    val (at, a, b) = state
    action match {
      case "Left"  => (0, a, b)
      case "Right" => (1, a, b)
      case "Suck"  => if (at == 0) (at, false, b) else (at, a, false)
      case _       => state
    }
  }

  /** One point per clean square after each step, minus the penalty for each move. */
  def scoreOf(start: TwoSquare, actions: List[String], penalty: Int): Int =
    actions
      .foldLeft((start, 0)) {
        case ((state, score), action) =>
          val s     = next(state, action)
          val moved = if (action == "Left" || action == "Right") penalty else 0
          (s, score + (if (s._2) 0 else 1) + (if (s._3) 0 else 1) - moved)
      }
      ._2

  /** An agent of the two-square world: from the location and whether it is dirty to an action. */
  trait TwoSquareAgent {
    def act(at: Int, dirty: Boolean): String
  }

  val reflexTwoSquare: TwoSquareAgent = new TwoSquareAgent {
    def act(at: Int, dirty: Boolean): String = if (dirty) "Suck" else if (at == 0) "Right" else "Left"
  }

  /** The model-based agent remembers which squares it knows to be clean, and stays once both are. */
  final class ModelBasedTwoSquare extends TwoSquareAgent {
    private val clean = Array(false, false)
    def act(at: Int, dirty: Boolean): String =
      if (dirty) {
        clean(at) = true
        "Suck"
      } else {
        clean(at) = true
        if (clean(1 - at)) "NoOp" else if (at == 0) "Right" else "Left"
      }
  }

  def runTwoSquare(agent: TwoSquareAgent, start: TwoSquare, steps: Int, penalty: Int): (Int, List[String]) = {
    val actions = (1 to steps)
      .foldLeft((start, List.empty[String])) {
        case ((state, acc), _) =>
          val dirty  = if (state._1 == 0) state._2 else state._3
          val action = agent.act(state._1, dirty)
          (next(state, action), action :: acc)
      }
      ._2
      .reverse
    (scoreOf(start, actions, penalty), actions)
  }

  /** The directions right, down, left and up: turning right is the next one. */
  val directions: Vector[(Int, Int)] = Vector((1, 0), (0, 1), (-1, 0), (0, -1))

  /** A square room of the given size with walls all around, obstacles and dirt; the agent starts at (1, 1) facing
    * right and perceives whether its square is dirty and whether its last move bumped.
    */
  final class Room(size: Int, obstacles: Set[(Int, Int)], initialDirt: Set[(Int, Int)]) {
    var dirt: Set[(Int, Int)] = initialDirt
    var position: (Int, Int)  = (1, 1)
    var heading: Int          = 0
    var bumped: Boolean       = false

    def blocked(cell: (Int, Int)): Boolean =
      cell._1 <= 0 || cell._2 <= 0 || cell._1 >= size - 1 || cell._2 >= size - 1 || obstacles.contains(cell)

    def step(program: ((Boolean, Boolean)) => String): Unit =
      program((dirt.contains(position), bumped)) match {
        case "Suck" =>
          dirt -= position
          bumped = false
        case "TurnLeft" =>
          heading = (heading + 3) % 4
          bumped = false
        case "TurnRight" =>
          heading = (heading + 1) % 4
          bumped = false
        case _ =>
          val ahead = (position._1 + directions(heading)._1, position._2 + directions(heading)._2)
          bumped = blocked(ahead)
          if (!bumped) position = ahead
      }

    /** The squares reachable from (1, 1), by breadth-first search. */
    def reachable: Set[(Int, Int)] = {
      @scala.annotation.tailrec
      def loop(frontier: List[(Int, Int)], seen: Set[(Int, Int)]): Set[(Int, Int)] = frontier match {
        case Nil => seen
        case (x, y) :: rest =>
          val next = List((x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)).filterNot(c => blocked(c) || seen.contains(c))
          loop(rest ++ next, seen ++ next)
      }
      loop(List((1, 1)), Set((1, 1)))
    }
  }

  def turn(random: Random): String = if (random.nextDouble() < 0.5) "TurnLeft" else "TurnRight"

  /** Sucks the dirt, turns at random after a bump, and otherwise moves forward or turns at random. */
  def randomizedReflex(random: Random): ((Boolean, Boolean)) => String = {
    case (true, _) => "Suck"
    case (_, true) => turn(random)
    case _ =>
      val r = random.nextDouble()
      if (r < 0.7) "Forward" else if (r < 0.85) "TurnLeft" else "TurnRight"
  }

  val deterministicReflex: ((Boolean, Boolean)) => String = {
    case (true, _) => "Suck"
    case (_, true) => "TurnRight"
    case _         => "Forward"
  }
}
