package aima.core.environment.wumpus

import aima.core.agent.StatelessAgent
import aima.core.logic.propositional.Symbol

/**
  * What a conjunction of literals over P<sub>x,y</sub>, W<sub>x,y</sub>, B<sub>x,y</sub> and S<sub>x,y</sub> entails
  * together with the atemporal wumpus physics (a square is breezy iff a pit is next to it, smelly iff the wumpus is
  * next to it, and there is exactly one wumpus), by model checking on the symbols that the literals constrain.
  *
  * @author Donato Meoli
  */
object WumpusLiterals {
  import WumpusKB._

  type Literals = Map[Symbol, Boolean]

  /** The models of the literals: pitModels lists the consistent truth values of the pits in the squares listed in
    * pits (the unknown pits next to a breeze), every other pit being false if a literal says so and unconstrained
    * otherwise; and wumpusSquares are the squares where the wumpus can be.
    */
  final case class WumpusModels(pits: List[Room], pitModels: List[List[Boolean]], wumpusSquares: List[Room])

  /** The models of the literals, or None if they are inconsistent. */
  def models(grid: Grid, literals: Literals): Option[WumpusModels] = {
    val stated   = grid.rooms.flatMap(r => literals.get(pit(r)).map(r -> _)).toMap
    val breezes = grid.rooms.flatMap(r => literals.get(breeze(r)).map(r -> _))
    val cleared = breezes.collect { case (r, false) => grid.adjacent(r) }.flatten
    if (cleared.exists(stated.get(_).contains(true))) None
    else {
      val known       = stated ++ cleared.map(_ -> false)
      val constraints = breezes.collect { case (r, true) => grid.adjacent(r) }
      val pits        = constraints.flatten.distinct.filterNot(known.contains).sortBy(r => (r.x, r.y))
      val assignments = pits.foldRight(List(List.empty[Boolean]))((_, rest) => rest.map(true :: _) ++ rest.map(false :: _))
      val pitModels = assignments.filter { values =>
        val model = known ++ pits.zip(values)
        constraints.forall(_.exists(model.get(_).contains(true)))
      }
      val possible = grid.rooms.filter { s =>
        !literals.get(wumpus(s)).contains(false) && grid.rooms.forall(t => t == s || !literals.get(wumpus(t)).contains(true))
      }
      val wumpusSquares = grid.rooms.foldLeft(possible) { (squares, s) =>
        literals.get(stench(s)).fold(squares)(smelly => squares.filter(w => grid.adjacent(s).contains(w) == smelly))
      }
      if (pitModels.isEmpty || wumpusSquares.isEmpty) None else Some(WumpusModels(pits, pitModels, wumpusSquares))
    }
  }

  /** The literals over P<sub>x,y</sub> and W<sub>x,y</sub> that the literals entail together with the wumpus physics
    * (section 7.7.3): the 1-CNF belief state that follows from them; None if they are inconsistent.
    */
  def entailed(grid: Grid, literals: Literals): Option[Literals] =
    models(grid, literals).map { m =>
      val stated   = grid.rooms.flatMap(r => literals.get(pit(r)).map(pit(r) -> _))
      val cleared = grid.rooms.filter(r => literals.get(breeze(r)).contains(false)).flatMap(grid.adjacent).map(pit(_) -> false)
      val decided = m.pits.zipWithIndex.flatMap {
        case (r, i) => m.pitModels.map(_(i)).distinct match {
          case List(v) => List(pit(r) -> v)
          case _       => Nil
        }
      }
      val wumpusLiterals = grid.rooms.flatMap { r =>
        if (!m.wumpusSquares.contains(r)) List(wumpus(r) -> false)
        else if (m.wumpusSquares.size == 1) List(wumpus(r) -> true)
        else Nil
      }
      (stated ++ cleared ++ decided ++ wumpusLiterals).toMap
    }
}

/**
  * The state of the [[OneCNFWumpusAgentProgram]]: the belief state, where the agent is and faces (by dead
  * reckoning), the squares it has visited, what it perceived in each square (breeze, stench), the squares it took
  * risks on with the candidates it had, and its plan.
  */
final case class OneCNFWumpusState(
    belief: WumpusLiterals.Literals,
    current: Room,
    orientation: Orientation,
    visited: Set[Room],
    observations: Map[Room, (Boolean, Boolean)],
    risks: Vector[(Room, List[Room])],
    plan: List[WumpusAction]
)

/**
  * A hybrid wumpus agent (figure 7.20) whose belief state is in 1-CNF, a conjunction of literals over the pits
  * P<sub>x,y</sub> and the wumpus W<sub>x,y</sub> (exercise 7.35 of the 3rd edition): after each percept the agent
  * keeps exactly the literals that the old belief state, the percept and the wumpus physics entail
  * ([[WumpusLiterals.entailed]]). Such a belief state cannot hold a disjunction like P<sub>3,1</sub> &or;
  * P<sub>2,2</sub>; with extraSymbols the agent also keeps the literals B<sub>x,y</sub> and S<sub>x,y</sub> of what
  * it perceived, which stand for the disjunctions of the physics, and then knows everything the full knowledge base
  * entails.
  *
  * The agent grabs the gold when it sees it, explores the unvisited squares it proves safe, otherwise takes a risk
  * on an unvisited square next to a visited one that it cannot prove unsafe (chosen by chooseRisk among the
  * candidates, the first one by default), and otherwise climbs out of the cave; it never shoots.
  *
  * @author Donato Meoli
  */
final class OneCNFWumpusAgentProgram(
    grid: Grid,
    extraSymbols: Boolean,
    chooseRisk: (OneCNFWumpusState, List[Room]) => Room = (_, candidates) => candidates.head
) extends StatelessAgent[WumpusPercept, WumpusAction, OneCNFWumpusState] {
  import WumpusKB._

  private val start   = Room(1, 1)
  private val router  = new HybridWumpusAgentProgram(grid)
  private val percept = grid.rooms.flatMap(r => List(breeze(r), stench(r))).toSet

  def initialState: OneCNFWumpusState =
    OneCNFWumpusState(Map.empty, start, East, Set(start), Map.empty, Vector.empty, Nil)

  /** The belief state entails that the square has no pit and no wumpus. */
  def safe(belief: WumpusLiterals.Literals, r: Room): Boolean =
    belief.get(pit(r)).contains(false) && belief.get(wumpus(r)).contains(false)

  /** The belief state entails a pit or the wumpus in the square. */
  def unsafe(belief: WumpusLiterals.Literals, r: Room): Boolean =
    belief.get(pit(r)).contains(true) || belief.get(wumpus(r)).contains(true)

  override val agentFunction: AgentFunction = { (p, state) =>
    val here = state.current
    val literals = state.belief ++ Map(
      breeze(here) -> p.breeze,
      stench(here) -> p.stench,
      pit(here)    -> false,
      wumpus(here) -> false
    )
    // alive here, the agent knows there is no pit and no wumpus here: the literals are consistent
    val (belief, observations, glitter) = WumpusLiterals.entailed(grid, literals) match {
      case Some(entailed) =>
        val kept = if (extraSymbols) entailed ++ literals.filter { case (k, _) => percept(k) } else entailed
        (kept, state.observations + (here -> ((p.breeze, p.stench))), p.glitter)
      case None => (state.belief, state.observations, false)
    }
    val safeSquares = grid.rooms.filter(safe(belief, _)).toSet ++ state.visited
    def route(goals: Set[Room]) = router.planRoute(here, state.orientation, goals, safeSquares)

    val plan0 = if (glitter) Grab :: route(Set(start)) ++ List(Climb) else state.plan
    val plan1 = if (plan0.nonEmpty) plan0 else route(safeSquares -- state.visited)
    val (plan2, risks) =
      if (plan1.nonEmpty) (plan1, state.risks)
      else {
        val candidates = grid.rooms.filter { r =>
          !state.visited(r) && !unsafe(belief, r) && grid.adjacent(r).exists(state.visited)
        }
        if (candidates.isEmpty) (plan1, state.risks)
        else {
          val target = chooseRisk(state.copy(belief = belief, observations = observations), candidates)
          (route(Set(target)), state.risks :+ ((target, candidates)))
        }
      }
    val plan3 = if (plan2.nonEmpty) plan2 else route(Set(start)) ++ List(Climb)

    val (action, rest) = plan3 match {
      case a :: as => (a, as)
      case Nil     => (Climb, Nil)
    }
    val ahead = state.orientation.ahead(here)
    val (next, facing) = action match {
      case Forward if grid.contains(ahead) => (ahead, state.orientation)
      case TurnLeft                        => (here, state.orientation.left)
      case TurnRight                       => (here, state.orientation.right)
      case _                               => (here, state.orientation)
    }
    (action, OneCNFWumpusState(belief, next, facing, state.visited + next, observations, risks, rest))
  }
}
