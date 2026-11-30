package aima.core.logic.propositional

import scala.annotation.tailrec
import scala.math.Ordering.Double.TotalOrdering

/**
  * Conflict-driven clause learning (section 7.6.1 of the 3rd and 4th edition, "component analysis", "clause
  * learning", "random restarts" and "clever indexing"), as in aima-python's logic.py (cdcl_satisfiable): a SAT solver
  * that, like DPLL, assigns a decision literal and propagates the unit clauses, but on a conflict it learns a new
  * clause and jumps back over the decisions that did not cause the conflict.
  *
  *  - Conflict analysis follows the first unique implication point (1UIP) scheme of Marques-Silva and Sakallah,
  *    GRASP: A search algorithm for propositional satisfiability (IEEE Transactions on Computers, 1999): the conflict
  *    clause is resolved with the antecedents of its literals of the current decision level, from the latest
  *    assigned, until a single literal of that level is left; the result is the learnt clause.
  *  - Backjumping is non-chronological: the search goes back to the second highest decision level of the learnt
  *    clause, where the clause is unit and asserts the negation of its 1UIP literal.
  *  - Unit propagation uses the two watched literals of Moskewicz, Madigan, Zhao, Zhang and Malik, Chaff:
  *    Engineering an efficient SAT solver (DAC 2001): each clause of two or more literals watches two of them (its
  *    first two), and is visited only when one of the two becomes false, to watch another literal not false or, if
  *    there is none, to propagate the other watched literal or to report the conflict. Nothing is undone on
  *    backjumping.
  *  - The decisions follow the VSIDS scores of Chaff (the literals of every learnt clause are bumped, then all the
  *    scores decay), or a branching heuristic of DPLL (see [[BranchingHeuristics]]) applied to the open clauses.
  *  - The restarts (back to decision level 0, keeping the learnt clauses) follow a restart strategy: never, the Luby
  *    sequence of Luby, Sinclair and Zuckerman, Optimal speedup of Las Vegas algorithms (Information Processing
  *    Letters, 1993), or the literal block distance (LBD) of the learnt clauses of Audemard and Simon, Predicting
  *    learnt clauses quality in modern SAT solvers (IJCAI 2009), the restart policy of Glucose.
  *
  * The solver state is immutable: a clause database indexed by position, whose clauses keep their watched literals in
  * the first two places, the lists of clauses watching each literal, the model with the decision level and the
  * antecedent clause of each assignment, and the trail of the assigned literals.
  *
  * @author Donato Meoli
  */
object CDCLSatisfiable {
  import BranchingHeuristics.BranchingHeuristic

  /** A restart strategy: whether to restart, given the conflicts so far, the restarts so far (starting from 1), the
    * LBDs of the clauses learnt since the last restart and the sum of the LBDs of all the learnt clauses.
    */
  type RestartStrategy = (Int, Int, List[Int], Int) => Boolean

  /** Never restart. */
  val noRestart: RestartStrategy = (_, _, _, _) => false

  /** The i-th term (from 1) of the Luby sequence 1, 1, 2, 1, 1, 2, 4, 1, 1, 2, 1, 1, 2, 4, 8, ... */
  def lubySequence(i: Int): Int = {
    @tailrec def term(i: Int, k: Int): Int =
      if (i == (1 << k) - 1) 1 << (k - 1)
      else if ((1 << (k - 1)) <= i && i < (1 << k) - 1) term(i - (1 << (k - 1)) + 1, 1)
      else term(i, k + 1)
    term(i, 1)
  }

  /** Restart after unit times the r-th term of the Luby sequence conflicts since the r-th restart. */
  def lubyWith(unit: Int): RestartStrategy =
    (_, restarts, queueLbd, _) => unit * lubySequence(restarts) == queueLbd.size

  /** The Luby restarts with unit 512, as in aima-python. */
  val luby: RestartStrategy = lubyWith(512)

  /** Restart when at least x clauses have been learnt since the last restart and their average LBD, times k, is above
    * the average LBD of all the learnt clauses.
    */
  def glucoseWith(x: Int, k: Double): RestartStrategy =
    (conflicts, _, queueLbd, sumLbd) =>
      queueLbd.size >= x && queueLbd.sum.toDouble / queueLbd.size * k > sumLbd.toDouble / conflicts

  /** The Glucose restarts with x = 100 and k = 0.7, as in aima-python. */
  val glucose: RestartStrategy = glucoseWith(100, 0.7)

  def apply(s: Sentence): Boolean = satisfyingModel(s).isDefined

  /** A model that satisfies the sentence, if any. */
  def satisfyingModel(s: Sentence): Option[Model] = cdcl(CNF(s), s.symbols)

  /** A model that satisfies the sentence, if any, with the restart strategy. */
  def satisfyingModel(s: Sentence, restartStrategy: RestartStrategy): Option[Model] =
    cdcl(CNF(s), s.symbols, restartStrategy, 0.95, None)

  /** A model that satisfies a set of clauses, if any. */
  def solve(clauses: Set[Clause]): Option[Model] = cdcl(clauses, CNF.symbols(clauses))

  /** CDCL as a SAT solver of SATPLAN (see aima.core.planning.SATPlan.SATSolver). */
  val satSolver: (Set[Clause], List[Symbol]) => Option[Model] = cdcl(_, _)

  /** A model of the clauses that assigns every symbol (those given, then those of the clauses), if any. */
  def cdcl(clauses: Set[Clause], symbols: List[Symbol]): Option[Model] =
    cdcl(clauses, symbols, noRestart, 0.95, None)

  /**
    * CDCL with a restart strategy, the decay of the VSIDS scores and, optionally, a branching heuristic of DPLL in
    * place of VSIDS for the decisions.
    */
  def cdcl(
      clauses: Set[Clause],
      symbols: List[Symbol],
      restartStrategy: RestartStrategy,
      vsidsDecay: Double,
      heuristic: Option[BranchingHeuristic]
  ): Option[Model] =
    if (clauses.contains(Set.empty[Literal])) None
    else {
      val allSymbols = (symbols ++ CNF.symbols(clauses)).distinct
      val database   = clauses.toVector.filterNot(CNF.isTautology).map(_.toVector)
      val watches = database.zipWithIndex
        .filter(_._1.size >= 2)
        .flatMap { case (c, i) => List(c(0) -> i, c(1) -> i) }
        .groupMap(_._1)(_._2)
        .map { case (l, ids) => l -> ids.toList }
      val initial = Solver(database, watches, Map.empty, Map.empty, Map.empty, Nil, Nil, 0, Map.empty)
      val units   = database.zipWithIndex.collect { case (c, i) if c.size == 1 => (c(0), i) }
      units
        .foldLeft(Option(initial)) {
          case (acc, (l, i)) =>
            acc.flatMap { s =>
              s.value(l) match {
                case Some(true)  => Some(s)
                case Some(false) => None
                case None        => Some(s.assign(l, Some(i)))
              }
            }
        }
        .flatMap(search(_, allSymbols, restartStrategy, vsidsDecay, heuristic, 0, 1, Nil, 0))
    }

  /** The state of the solver. */
  private final case class Solver(
      clauses: Vector[Vector[Literal]],
      watches: Map[Literal, List[Int]],
      model: Model,
      level: Map[Symbol, Int],
      reason: Map[Symbol, Int],
      trail: List[Literal],
      queue: List[Literal],
      decisionLevel: Int,
      scores: Map[Literal, Double]
  ) {
    def value(l: Literal): Option[Boolean] = l.value(model)

    /** The state with l true, at the current decision level, implied by the antecedent clause (or a decision). */
    def assign(l: Literal, antecedent: Option[Int]): Solver =
      copy(
        model = model.updated(l.symbol, l.positive),
        level = level.updated(l.symbol, decisionLevel),
        reason = antecedent.fold(reason - l.symbol)(reason.updated(l.symbol, _)),
        trail = l :: trail,
        queue = queue :+ l
      )

    def watch(l: Literal, clause: Int): Solver = copy(watches = watches.updated(l, clause :: watches.getOrElse(l, Nil)))

    /** The state with every assignment above the level undone. */
    def backjump(to: Int): Solver = {
      val (undone, kept) = trail.span(l => level(l.symbol) > to)
      val symbols        = undone.map(_.symbol)
      copy(
        model = model -- symbols,
        level = level -- symbols,
        reason = reason -- symbols,
        trail = kept,
        queue = queue.filter(l => level(l.symbol) <= to),
        decisionLevel = to
      )
    }

    def score(l: Literal): Double = scores.getOrElse(l, 0.0)
  }

  @tailrec private def search(
      s: Solver,
      symbols: List[Symbol],
      restartStrategy: RestartStrategy,
      vsidsDecay: Double,
      heuristic: Option[BranchingHeuristic],
      conflicts: Int,
      restarts: Int,
      queueLbd: List[Int],
      sumLbd: Int
  ): Option[Model] =
    propagate(s) match {
      case Left(_) if s.decisionLevel == 0 => None
      case Left((conflicted, conflict)) =>
        val (learnt, backjumpLevel, lbd) = analyze(conflicted, conflict)
        val jumped                        = conflicted.backjump(backjumpLevel)
        val index                         = jumped.clauses.size
        val watched =
          if (learnt.size >= 2) jumped.watch(learnt(0), index).watch(learnt(1), index) else jumped
        val bumped = learnt.foldLeft(watched.scores)((acc, l) => acc.updated(l, acc.getOrElse(l, 0.0) + 1))
        val learned = watched
          .copy(clauses = watched.clauses :+ learnt, scores = bumped.map { case (l, v) => l -> v * vsidsDecay })
          .assign(learnt(0), Some(index))
        val queue = queueLbd :+ lbd
        if (restartStrategy(conflicts + 1, restarts, queue, sumLbd + lbd))
          search(learned.backjump(0), symbols, restartStrategy, vsidsDecay, heuristic, conflicts + 1, restarts + 1, Nil,
            sumLbd + lbd)
        else
          search(learned, symbols, restartStrategy, vsidsDecay, heuristic, conflicts + 1, restarts, queue, sumLbd + lbd)
      case Right(propagated) =>
        symbols.filterNot(propagated.model.contains) match {
          case Nil => Some(propagated.model)
          case unassigned =>
            val decision = propagated.copy(decisionLevel = propagated.decisionLevel + 1)
            search(
              decision.assign(decide(decision, unassigned, heuristic), None),
              symbols,
              restartStrategy,
              vsidsDecay,
              heuristic,
              conflicts,
              restarts,
              queueLbd,
              sumLbd
            )
        }
    }

  /** The decision literal: by VSIDS, the unassigned symbol with the highest score of its two literals, with the sign
    * of the higher one; or by the branching heuristic on the clauses not yet true, without their false literals.
    */
  private def decide(s: Solver, unassigned: List[Symbol], heuristic: Option[BranchingHeuristic]): Literal =
    heuristic match {
      case None =>
        val p = unassigned.maxBy(p => s.score(Literal(p, positive = true)) + s.score(Literal(p, positive = false)))
        Literal(p, s.score(Literal(p, positive = true)) >= s.score(Literal(p, positive = false)))
      case Some(h) =>
        val open = s.clauses.iterator
          .filterNot(_.exists(s.value(_).contains(true)))
          .map(_.filterNot(s.value(_).contains(false)).toSet)
          .toSet
        val (p, value) = h(unassigned, open)
        Literal(p, value)
    }

  /** Unit propagation of the queued assignments: the propagated state, or the state and the index of a conflict
    * clause.
    */
  @tailrec private def propagate(s: Solver): Either[(Solver, Int), Solver] = s.queue match {
    case Nil => Right(s)
    case l :: rest =>
      val falsified = l.negated
      visit(s.copy(queue = rest), falsified, s.watches.getOrElse(falsified, Nil), Nil) match {
        case Right(next)    => propagate(next)
        case left @ Left(_) => left
      }
  }

  /** Visits the clauses watching the falsified literal, which keep watching it only if they find no other literal. */
  @tailrec private def visit(
      s: Solver,
      falsified: Literal,
      toVisit: List[Int],
      keep: List[Int]
  ): Either[(Solver, Int), Solver] = toVisit match {
    case Nil => Right(s.copy(watches = s.watches.updated(falsified, keep)))
    case i :: rest =>
      val original = s.clauses(i)
      // the falsified literal goes second
      val c       = if (original(0) == falsified) original.updated(0, original(1)).updated(1, falsified) else original
      val other   = c(0)
      val swapped = s.copy(clauses = s.clauses.updated(i, c))
      if (s.value(other).contains(true)) visit(swapped, falsified, rest, i :: keep)
      else
        (2 until c.size).find(k => !s.value(c(k)).contains(false)) match {
          case Some(k) =>
            val moved = swapped.copy(clauses = swapped.clauses.updated(i, c.updated(1, c(k)).updated(k, falsified)))
            visit(moved.watch(c(k), i), falsified, rest, keep)
          case None if s.value(other).contains(false) =>
            Left((swapped.copy(watches = swapped.watches.updated(falsified, keep ++ (i :: rest))), i))
          case None => visit(swapped.assign(other, Some(i)), falsified, rest, i :: keep)
        }
  }

  /**
    * The 1UIP conflict analysis: the learnt clause, with its literal of the current decision level first and one of
    * the highest other level second, the level to jump back to and the LBD of the clause (the number of distinct
    * decision levels of its literals).
    */
  private def analyze(s: Solver, conflict: Int): (Vector[Literal], Int, Int) = {
    val dl = s.decisionLevel
    def atLevel(c: Set[Literal]): Int = c.count(l => s.level(l.symbol) == dl)

    @tailrec def resolve(clause: Set[Literal], trail: List[Literal]): Set[Literal] =
      if (atLevel(clause) <= 1) clause
      else
        trail match {
          case l :: rest if clause.contains(l.negated) =>
            val antecedent = s.clauses(s.reason(l.symbol)).toSet
            resolve((clause - l.negated) ++ (antecedent - l), rest)
          case _ :: rest => resolve(clause, rest)
          case Nil       => clause
        }

    val learnt          = resolve(s.clauses(conflict).toSet, s.trail)
    val (uip, others)   = learnt.toList.partition(l => s.level(l.symbol) == dl)
    val sortedOthers    = others.sortBy(l => -s.level(l.symbol))
    val backjumpLevel   = sortedOthers.headOption.fold(0)(l => s.level(l.symbol))
    val lbd             = learnt.map(l => s.level(l.symbol)).size
    ((uip ++ sortedOthers).toVector, backjumpLevel, lbd)
  }
}
