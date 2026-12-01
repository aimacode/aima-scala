package aima.core.environment.wumpus

import aima.core.logic.propositional.Not
import org.specs2.mutable.Specification

import scala.annotation.tailrec

/**
  * @author Donato Meoli
  */
class HybridWumpusAgentSpec extends Specification {

  private val grid = Grid(4, 4)

  /** The cave of figure 7.2. */
  private val cave = WumpusCave(grid, wumpus = Room(1, 3), pits = Set(Room(3, 1), Room(3, 3), Room(4, 4)), gold = Room(2, 3))

  private def run(
      cave: WumpusCave,
      maxSteps: Int
  ): (WumpusWorldState, List[WumpusAction], HybridWumpusAgentState) = {
    val program = new HybridWumpusAgentProgram(cave.grid)

    @tailrec def loop(
        world: WumpusWorldState,
        state: HybridWumpusAgentState,
        actions: List[WumpusAction],
        steps: Int
    ): (WumpusWorldState, List[WumpusAction], HybridWumpusAgentState) =
      if (steps == 0 || world.climbedOut || !world.agentAlive) (world, actions.reverse, state)
      else {
        val (action, next) = program.agentFunction(WumpusWorld.percept(world), state)
        loop(WumpusWorld.execute(world, action), next, action :: actions, steps - 1)
      }

    loop(WumpusWorldState(cave), program.initialState, Nil, maxSteps)
  }

  "the wumpus world" should {
    "give the percepts of figure 7.3" in {
      val start = WumpusWorldState(cave)
      WumpusWorld.percept(start) must_== WumpusPercept(false, false, false, false, false)
      WumpusWorld.percept(start.copy(agent = Room(2, 1))) must_== WumpusPercept(false, true, false, false, false)
      WumpusWorld.percept(start.copy(agent = Room(1, 2))) must_== WumpusPercept(true, false, false, false, false)
    }
    "kill the wumpus hit by the arrow" in {
      val facingNorth = WumpusWorldState(cave, orientation = North)
      val shot        = WumpusWorld.execute(facingNorth, Shoot)
      (shot.wumpusAlive, shot.hasArrow, WumpusWorld.percept(shot).scream) must_== ((false, false, true))
    }
  }

  "HYBRID-WUMPUS-AGENT" should {
    "infer the wumpus in [1,3] and the pit in [3,1] after visiting [1,1], [2,1] and [1,2]" in {
      val kb = WumpusKB
        .physics(grid)
        .tell(Not(WumpusKB.breeze(Room(1, 1))))
        .tell(Not(WumpusKB.stench(Room(1, 1))))
        .tell(WumpusKB.breeze(Room(2, 1)))
        .tell(Not(WumpusKB.stench(Room(2, 1))))
        .tell(Not(WumpusKB.breeze(Room(1, 2))))
        .tell(WumpusKB.stench(Room(1, 2)))
      List(
        kb.ask(WumpusKB.wumpus(Room(1, 3))),
        kb.ask(WumpusKB.pit(Room(3, 1))),
        kb.ask(Not(WumpusKB.pit(Room(2, 2)))),
        kb.ask(Not(WumpusKB.wumpus(Room(2, 2)))),
        kb.ask(WumpusKB.pit(Room(4, 4)))
      ) must_== List(true, true, true, true, false)
    }
    "explore the cave of figure 7.2 safely, grab the gold and climb out of [1,1]" in {
      val (world, actions, _) = run(cave, 200)
      (world.agentAlive, world.hasGold, world.climbedOut, world.agent) must_== ((true, true, true, Room(1, 1)))
      actions.count(_ == Grab) must_== 1
      actions.contains(Shoot) must beFalse
    }
    "grab the gold in the start square and climb out at once" in {
      val goldHere            = cave.copy(gold = Room(1, 1))
      val (world, actions, _) = run(goldHere, 10)
      (actions must_== List(Grab, Climb)) and ((world.hasGold, world.climbedOut) must_== ((true, true)))
    }
    "start by moving to [2,1], the first safe square it finds" in {
      val (_, actions, state) = run(cave, 1)
      (actions, state.current, state.safe) must_== ((List(Forward), Room(2, 1), Set(Room(1, 1), Room(1, 2), Room(2, 1))))
    }
    "shoot the wumpus when no safe square is left unvisited" in {
      // after [1,1], [2,1] and [1,2] the agent knows the wumpus is in [1,3], but no unvisited square is safe:
      // it shoots north from [1,2] and kills the wumpus
      val trapped = WumpusCave(Grid(3, 3), wumpus = Room(1, 3), pits = Set(Room(2, 2)), gold = Room(3, 3))
      val (world, actions, _) = run(trapped, 60)
      (actions.contains(Shoot), world.wumpusAlive) must_== ((true, false))
    }
  }
}
