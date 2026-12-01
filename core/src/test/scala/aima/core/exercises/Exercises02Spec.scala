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

  /** The scores of the reflex agent over 1000 steps of the two-square world, one action per step, for A and B clean
    * or dirty and the agent in A or B, in this order.
    */
  lazy val bookScores: List[Int] = for {
    a  <- List(false, true)
    b  <- List(false, true)
    at <- List(0, 1)
  } yield Exercises02Models.runTwoSquare(Exercises02Models.reflexTwoSquare, (at, a, b), 1000, 0)._1

  // 2-Intelligent-Agent/ex_11
  "ch02_ex11: the simulator scores a run with the clean squares of every step of its history" in {
    val steps = 7
    allConfigurations.forall { place =>
      val (score, _) = recomputedScore(reflexAgent(), place, steps)
      EnvironmentSimulator.testAgent(reflexAgent, List(place), steps, new VacuumPerformanceMeasure) == score
    } must beTrue
    // the reflex agent averages 1999.25 over the 8 configurations, as in the community answer; the agent of the
    // simulator acts on each of its two percepts, sucking and moving in the same step, so the one-action model of
    // the two-square world scores it
    bookScores.sum / 8.0 must beEqualTo(1999.25)
  }

  // 2-Intelligent-Agent/ex_12
  "ch02_ex12: the reflex agent cleans every one of the 8 configurations, with the average score recomputed" in {
    val steps = 10
    val runs  = allConfigurations.map(place => recomputedScore(reflexAgent(), place, steps))
    runs.forall { case (_, last) => last.isClean() } must beTrue
    val average = runs.map(_._1).sum / runs.size
    EnvironmentSimulator.testAgent(reflexAgent, allConfigurations, steps, new VacuumPerformanceMeasure) must
      beCloseTo(average, 1e-9)
    // as in the community answer, with one action per step as in exercise 2
    bookScores must beEqualTo(List(2000, 2000, 1999, 2000, 2000, 1999, 1998, 1998))
    bookScores.sum / 8.0 must beEqualTo(1999.25)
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
    // over 1000 steps, starting in A, as in the community answer
    List((false, false) -> 2000, (true, false) -> 2000, (false, true) -> 1999, (true, true) -> 1998).map {
      case ((a, b), _) => runTwoSquare(reflexTwoSquare, (0, a, b), 1000, 0)._1
    } must beEqualTo(List(2000, 2000, 1999, 1998))
    // going to B first when both are dirty scores 1996, as in the community answer
    scoreOf((0, true, true), List("Right", "Suck", "Left", "Suck") ++ List.fill(996)("NoOp"), 0) must
      beEqualTo(1996)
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
    // the explorer that keeps its position by dead reckoning and explores depth first finds every reachable square
    // and the dirt in these steps, as in the community answer
    val layouts = List(
      (6, 6, Set.empty[(Int, Int)], Set((2, 2), (3, 3), (1, 4))),
      (7, 5, Set((3, 1), (3, 2)), Set((4, 1), (2, 3), (5, 3))),
      (8, 6, Set((2, 2), (3, 2), (5, 3), (5, 4)), Set((4, 3), (6, 1), (1, 4)))
    )
    layouts.map {
      case (width, height, walls, dirt) =>
        val explored = new Room(width, height, walls, dirt)
        val cells    = explored.reachable
        val explorer = new BumpOnlyExplorer
        val seen     = scala.collection.mutable.Set(explored.position)
        var done     = -1
        for (t <- 1 to 16 * cells.size) {
          explored.step(explorer.act)
          seen += explored.position
          if (done < 0 && seen.toSet == cells && explored.dirt.isEmpty) done = t
        }
        (cells.size, done)
    } must beEqualTo(List((16, 36), (13, 35), (20, 79)))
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
  final class Room(width: Int, height: Int, obstacles: Set[(Int, Int)], initialDirt: Set[(Int, Int)]) {
    def this(size: Int, obstacles: Set[(Int, Int)], initialDirt: Set[(Int, Int)]) =
      this(size, size, obstacles, initialDirt)

    var dirt: Set[(Int, Int)] = initialDirt
    var position: (Int, Int)  = (1, 1)
    var heading: Int          = 0
    var bumped: Boolean       = false

    def blocked(cell: (Int, Int)): Boolean =
      cell._1 <= 0 || cell._2 <= 0 || cell._1 >= width - 1 || cell._2 >= height - 1 || obstacles.contains(cell)

    def step(program: ((Boolean, Boolean)) => String): Unit =
      program((dirt.contains(position), bumped)) match {
        case "Suck" =>
          dirt -= position
          bumped = false
        case "NoOp" =>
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

  /** A reflex agent with state that uses only the dirt and bump percepts: it keeps its position relative to the start
    * by dead reckoning and explores depth first, trying the directions right, left, up and down in this order.
    */
  final class BumpOnlyExplorer {
    private val order   = List(0, 2, 3, 1)
    private var pos     = (0, 0)
    private var heading = 0
    private val visited = scala.collection.mutable.Set((0, 0))
    private val blocked = scala.collection.mutable.Set.empty[(Int, Int)]
    private var path    = List.empty[(Int, Int)]
    private var pending = Option.empty[(Int, Boolean)]
    private var plan    = List.empty[String]

    private def neighbour(d: Int): (Int, Int) = (pos._1 + directions(d)._1, pos._2 + directions(d)._2)

    private def go(d: Int, backtracking: Boolean): Unit = {
      val turns = ((d - heading) % 4 + 4) % 4
      plan = (if (turns == 3) List("TurnLeft") else List.fill(turns)("TurnRight")) :+ "Forward"
      pending = Some((d, backtracking))
    }

    def act(percept: (Boolean, Boolean)): String = {
      val (dirty, bump) = percept
      if (dirty) "Suck"
      else if (plan.nonEmpty) {
        val action = plan.head
        plan = plan.tail
        if (action == "TurnRight") heading = (heading + 1) % 4
        else if (action == "TurnLeft") heading = (heading + 3) % 4
        action
      } else {
        pending.foreach {
          case (d, backtracking) =>
            pending = None
            val target = neighbour(d)
            if (bump) blocked += target
            else {
              if (!backtracking) path = pos :: path
              pos = target
              visited += target
            }
        }
        order.find(d => !visited.contains(neighbour(d)) && !blocked.contains(neighbour(d))) match {
          case Some(d) =>
            go(d, backtracking = false)
            act(percept)
          case None =>
            path match {
              case Nil => "NoOp"
              case back :: rest =>
                path = rest
                go(directions.indexOf((back._1 - pos._1, back._2 - pos._2)), backtracking = true)
                act(percept)
            }
        }
      }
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
