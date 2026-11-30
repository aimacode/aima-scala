package aima.core.environment.wumpus

import aima.core.agent.StatelessAgent
import aima.core.logic.propositional.{Iff, Not, Or, PropKB, Sentence, Symbol}

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/**
  * The atemporal "wumpus physics" of section 7.4.3 and 7.7: a square is breezy iff a neighbouring square has a pit,
  * it is smelly iff it or a neighbouring square has the wumpus, there is exactly one wumpus, and [1,1] has neither a pit
  * nor the wumpus.
  *
  * @author Donato Meoli
  */
object WumpusKB {
  def pit(r: Room): Symbol    = Symbol(s"P${r.x},${r.y}")
  def wumpus(r: Room): Symbol = Symbol(s"W${r.x},${r.y}")
  def breeze(r: Room): Symbol = Symbol(s"B${r.x},${r.y}")
  def stench(r: Room): Symbol = Symbol(s"S${r.x},${r.y}")

  def physics(grid: Grid): PropKB = {
    val start = Room(1, 1)
    val squares: List[Sentence] = grid.rooms.flatMap { r =>
      List(
        Iff(breeze(r), Sentence.disjunction(grid.adjacent(r).map(pit))),
        Iff(stench(r), Sentence.disjunction((r :: grid.adjacent(r)).map(wumpus)))
      )
    }
    val atMostOneWumpus: List[Sentence] = for {
      (r1, i) <- grid.rooms.zipWithIndex
      r2      <- grid.rooms.drop(i + 1)
    } yield Or(Not(wumpus(r1)), Not(wumpus(r2)))
    val atLeastOneWumpus = Sentence.disjunction(grid.rooms.map(wumpus))
    PropKB(Not(pit(start)) :: Not(wumpus(start)) :: atLeastOneWumpus :: squares ++ atMostOneWumpus: _*)
  }
}

/**
  * The persistent state of the hybrid wumpus agent: the KB, the time, the current plan and what the agent knows of
  * itself (where it is, where it faces, whether it has the arrow, whether the wumpus is alive), the squares it has
  * visited and those it already knows to be safe.
  */
final case class HybridWumpusAgentState(
    kb: PropKB,
    t: Int,
    plan: List[WumpusAction],
    current: Room,
    orientation: Orientation,
    hasArrow: Boolean,
    wumpusAlive: Boolean,
    visited: Set[Room],
    safe: Set[Room]
)

/**
  * <pre>
  * function HYBRID-WUMPUS-AGENT(percept) returns an action
  *   inputs: percept, a list, [stench, breeze, glitter, bump, scream]
  *   persistent: KB, a knowledge base, initially the atemporal "wumpus physics"
  *               t, a counter, initially 0, indicating time
  *               plan, an action sequence, initially empty
  *
  *   TELL(KB, MAKE-PERCEPT-SENTENCE(percept, t))
  *   TELL the KB the temporal "physics" sentences for time t
  *   safe &larr; {[x, y] : ASK(KB, OK<sup>t</sup><sub>x,y</sub>) = true}
  *   if ASK(KB, Glitter<sup>t</sup>) = true then
  *     plan &larr; [Grab] + PLAN-ROUTE(current, {[1,1]}, safe) + [Climb]
  *   if plan is empty then
  *     unvisited &larr; {[x, y] : ASK(KB, L<sup>t'</sup><sub>x,y</sub>) = false for all t' &le; t}
  *     plan &larr; PLAN-ROUTE(current, unvisited &cap; safe, safe)
  *   if plan is empty and ASK(KB, HaveArrow<sup>t</sup>) = true then
  *     possible_wumpus &larr; {[x, y] : ASK(KB, &not; W<sub>x,y</sub>) = false}
  *     plan &larr; PLAN-SHOT(current, possible_wumpus, safe)
  *   if plan is empty then // no choice but to take a risk
  *     not_unsafe &larr; {[x, y] : ASK(KB, &not; OK<sup>t</sup><sub>x,y</sub>) = false}
  *     plan &larr; PLAN-ROUTE(current, unvisited &cap; not_unsafe, safe)
  *   if plan is empty then
  *     plan &larr; PLAN-ROUTE(current, {[1, 1]}, safe) + [Climb]
  *   action &larr; POP(plan)
  *   TELL(KB, MAKE-ACTION-SENTENCE(action, t))
  *   t &larr; t + 1
  *   return action
  *
  * function PLAN-ROUTE(current, goals, allowed) returns an action sequence
  *   inputs: current, the agent's current position
  *           goals, a set of squares; try to plan a route to one of them
  *           allowed, a set of squares that can form part of the route
  *
  *   problem &larr; ROUTE-PROBLEM(current, goals, allowed)
  *   return SEARCH(problem) // Any search algorithm from Chapter 3
  * </pre>
  *
  * Figure 7.20 (3rd and 4th edition): a hybrid agent program for the wumpus world.
  *
  * The actions are deterministic and the agent knows where it starts, so its location, orientation and arrow are
  * tracked in the agent state rather than inferred from the successor-state axioms of section 7.7.1: the KB keeps
  * the atemporal physics, and the percept sentence tells it whether the current square is breezy and smelly (and
  * that it holds no pit, nor a live wumpus). Hence OK<sup>t</sup><sub>x,y</sub>, which stands for
  * &not;P<sub>x,y</sub> &and; &not;(W<sub>x,y</sub> &and; WumpusAlive<sup>t</sup>), is asked as &not;P<sub>x,y</sub>
  * and, while the wumpus is alive, &not;W<sub>x,y</sub>; and there is no action sentence to tell. PLAN-ROUTE is a
  * breadth-first search over the pairs (square, orientation).
  *
  * @author Donato Meoli
  */
final class HybridWumpusAgentProgram(grid: Grid)
    extends StatelessAgent[WumpusPercept, WumpusAction, HybridWumpusAgentState] {
  import WumpusKB._

  private val start = Room(1, 1)

  def initialState: HybridWumpusAgentState =
    HybridWumpusAgentState(
      WumpusKB.physics(grid),
      0,
      Nil,
      start,
      East,
      hasArrow = true,
      wumpusAlive = true,
      visited = Set.empty,
      safe = Set.empty
    )

  override val agentFunction: AgentFunction = { (percept, state) =>
    val here        = state.current
    val facing      = state.orientation
    val wumpusAlive = state.wumpusAlive && !percept.scream
    val kb          = state.kb.tell(makePerceptSentence(percept, here, wumpusAlive))
    val visited     = state.visited + here
    val safe        = state.safe ++ grid.rooms.filter(r => r == here || (!state.safe(r) && ok(kb, r, wumpusAlive)))
    val unvisited   = grid.rooms.filterNot(visited).toSet

    val plan0 =
      if (percept.glitter) Grab :: planRoute(here, facing, Set(start), safe) ++ List(Climb)
      else state.plan
    val plan1 = if (plan0.nonEmpty) plan0 else planRoute(here, facing, unvisited & safe, safe)
    val plan2 =
      if (plan1.nonEmpty || !state.hasArrow) plan1
      else {
        val possibleWumpus = grid.rooms.filterNot(r => kb.ask(Not(wumpus(r)))).toSet
        planShot(here, facing, possibleWumpus, safe)
      }
    val plan3 =
      if (plan2.nonEmpty) plan2
      else {
        val notUnsafe = grid.rooms.filterNot(r => kb.ask(notOk(r, wumpusAlive))).toSet
        planRoute(here, facing, unvisited & notUnsafe, safe)
      }
    val plan4 = if (plan3.nonEmpty) plan3 else planRoute(here, facing, Set(start), safe) ++ List(Climb)

    val (action, rest) = plan4 match {
      case a :: as => (a, as)
      case Nil     => (Climb, Nil)
    }
    val (nextRoom, nextFacing) = action match {
      case Forward   => (if (grid.contains(facing.ahead(here))) facing.ahead(here) else here, facing)
      case TurnLeft  => (here, facing.left)
      case TurnRight => (here, facing.right)
      case _         => (here, facing)
    }
    val nextState = HybridWumpusAgentState(
      kb,
      state.t + 1,
      rest,
      nextRoom,
      nextFacing,
      state.hasArrow && action != Shoot,
      wumpusAlive,
      visited,
      safe
    )
    (action, nextState)
  }

  /** What the percept tells of the current square, which the agent knows to be free of pits and live wumpuses. */
  def makePerceptSentence(percept: WumpusPercept, here: Room, wumpusAlive: Boolean): Sentence = {
    val breezy = if (percept.breeze) breeze(here) else Not(breeze(here))
    val smelly = if (percept.stench) stench(here) else Not(stench(here))
    val free   = if (wumpusAlive) List(Not(pit(here)), Not(wumpus(here))) else List(Not(pit(here)))
    Sentence.conjunction(breezy :: smelly :: free)
  }

  /** ASK(KB, OK<sup>t</sup><sub>x,y</sub>). */
  def ok(kb: PropKB, r: Room, wumpusAlive: Boolean): Boolean =
    kb.ask(Not(pit(r))) && (!wumpusAlive || kb.ask(Not(wumpus(r))))

  /** The sentence &not;OK<sup>t</sup><sub>x,y</sub>. */
  def notOk(r: Room, wumpusAlive: Boolean): Sentence = if (wumpusAlive) Or(pit(r), wumpus(r)) else pit(r)

  /** PLAN-ROUTE: the shortest action sequence to one of the goals, through the allowed squares. */
  def planRoute(current: Room, facing: Orientation, goals: Set[Room], allowed: Set[Room]): List[WumpusAction] =
    route(current, facing, { case (r, _) => goals(r) }, r => allowed(r) || goals(r)).getOrElse(Nil)

  /**
    * PLAN-SHOT: the shortest action sequence, through the safe squares, to a square and an orientation that put
    * one of the possible wumpus squares in the line of fire, followed by Shoot.
    */
  def planShot(current: Room, facing: Orientation, possibleWumpus: Set[Room], safe: Set[Room]): List[WumpusAction] =
    route(
      current,
      facing,
      { case (r, o) => safe(r) && WumpusWorld.inLineOfFire(grid, r, o, possibleWumpus) },
      safe
    ).map(_ :+ Shoot).getOrElse(Nil)

  private def route(
      current: Room,
      facing: Orientation,
      isGoal: ((Room, Orientation)) => Boolean,
      allowed: Room => Boolean
  ): Option[List[WumpusAction]] = {
    type Node = (Room, Orientation)

    @tailrec def bfs(frontier: Queue[(Node, List[WumpusAction])], explored: Set[Node]): Option[List[WumpusAction]] =
      frontier.dequeueOption match {
        case None => None
        case Some(((node, path), rest)) =>
          if (isGoal(node)) Some(path.reverse)
          else {
            val (room, orientation) = node
            val ahead               = orientation.ahead(room)
            val moves: List[(WumpusAction, Node)] =
              List[(WumpusAction, Node)](TurnLeft -> ((room, orientation.left)), TurnRight -> ((room, orientation.right))) ++
                (if (grid.contains(ahead) && allowed(ahead)) List[(WumpusAction, Node)](Forward -> ((ahead, orientation)))
                 else Nil)
            val fresh = moves.filterNot { case (_, n) => explored(n) }
            bfs(rest.enqueueAll(fresh.map { case (a, n) => (n, a :: path) }), explored ++ fresh.map(_._2))
          }
      }

    bfs(Queue(((current, facing), List.empty[WumpusAction])), Set((current, facing)))
  }
}
