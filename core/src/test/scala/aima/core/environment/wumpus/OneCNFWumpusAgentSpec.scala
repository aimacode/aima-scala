package aima.core.environment.wumpus

import aima.core.logic.propositional.Not
import org.specs2.mutable.Specification

import scala.annotation.tailrec
import scala.util.Random

/**
  * @author Donato Meoli
  */
class OneCNFWumpusAgentSpec extends Specification {
  import WumpusKB._

  private val grid = Grid(4, 4)

  /** The percepts of figure 7.2 in [1,1], [2,1] and [1,2], with no pit and no wumpus in those squares. */
  private val figure72 = List(Room(1, 1) -> ((false, false)), Room(2, 1) -> ((true, false)), Room(1, 2) -> ((false, true)))
    .flatMap { case (r, (b, s)) => List(breeze(r) -> b, stench(r) -> s, pit(r) -> false, wumpus(r) -> false) }
    .toMap

  "the literals entailed with the wumpus physics" should {
    "find the pit in [3,1] and the wumpus in [1,3] of figure 7.2" in {
      val entailed = WumpusLiterals.entailed(grid, figure72).get
      entailed.get(pit(Room(3, 1))) must beSome(true)
      entailed.get(pit(Room(2, 2))) must beSome(false)
      entailed.get(wumpus(Room(1, 3))) must beSome(true)
      entailed.get(wumpus(Room(4, 4))) must beSome(false)
      entailed.get(pit(Room(4, 4))) must beNone
    }
    "be entailed by the knowledge base of the physics" in {
      val kb = figure72.foldLeft(physics(grid)) { case (k, (symbol, v)) => k.tell(if (v) symbol else Not(symbol)) }
      WumpusLiterals.entailed(grid, figure72).get.forall {
        case (symbol, v) => kb.ask(if (v) symbol else Not(symbol))
      } must beTrue
    }
    "detect inconsistent literals" in {
      WumpusLiterals.entailed(grid, Map(breeze(Room(1, 1)) -> false, pit(Room(2, 1)) -> true)) must beNone
      WumpusLiterals.entailed(grid, Map(stench(Room(1, 1)) -> true, stench(Room(4, 4)) -> true)) must beNone
    }
  }

  "a random cave" should {
    "keep [1,1] free of pits, of the wumpus and of the gold" in {
      (0 until 50).map(seed => WumpusCave.random(grid, new Random(seed.toLong))).forall { cave =>
        !cave.pits(Room(1, 1)) && cave.wumpus != Room(1, 1) && cave.gold != Room(1, 1)
      } must beTrue
    }
  }

  "the 1-CNF wumpus agent" should {
    "grab the gold next to the start and climb out" in {
      val cave    = WumpusCave(grid, Room(4, 4), Set.empty, Room(2, 1))
      val program = new OneCNFWumpusAgentProgram(grid, extraSymbols = false)
      @tailrec def loop(world: WumpusWorldState, state: OneCNFWumpusState, actions: List[WumpusAction]): List[WumpusAction] =
        if (world.climbedOut || actions.size > 20) actions.reverse
        else {
          val (action, next) = program.agentFunction(WumpusWorld.percept(world), state)
          loop(WumpusWorld.execute(world, action), next, action :: actions)
        }
      loop(WumpusWorldState(cave), program.initialState, Nil) must_==
        List(Forward, Grab, TurnLeft, TurnLeft, Forward, Climb)
    }
  }

  "the probabilistic wumpus agent" should {
    "rate the danger of the squares after a quiet [1,1]" in {
      val quiet  = Map(breeze(Room(1, 1)) -> false, stench(Room(1, 1)) -> false, pit(Room(1, 1)) -> false, wumpus(Room(1, 1)) -> false)
      val danger = ProbabilisticWumpusAgent.danger(grid, WumpusLiterals.entailed(grid, quiet).get ++ quiet)
      danger(Room(2, 1)) must_== 0.0
      // a pit with the prior 0.2, and the wumpus in one of the 13 squares it can be in
      danger(Room(4, 4)) must beCloseTo(1 - 0.8 * 12 / 13, 1e-12)
    }
  }
}
