package aima.core.planning

import aima.core.logic.fol.{Constant, Predicate, Term, Variable}

/**
  * The classical planning problems of section 10.1.
  *
  * @author Donato Meoli
  */
object PlanningProblems {

  def atom(name: String, args: Term*): Predicate = Predicate(name, args.toList)
  def pos(name: String, args: Term*): Literal    = Literal(atom(name, args: _*))
  def neg(name: String, args: Term*): Literal    = Literal(atom(name, args: _*), positive = false)

  /**
    * <pre>
    * Init(At(C<sub>1</sub>, SFO) &and; At(C<sub>2</sub>, JFK) &and; At(P<sub>1</sub>, SFO) &and; At(P<sub>2</sub>, JFK)
    *   &and; Cargo(C<sub>1</sub>) &and; Cargo(C<sub>2</sub>) &and; Plane(P<sub>1</sub>) &and; Plane(P<sub>2</sub>)
    *   &and; Airport(JFK) &and; Airport(SFO))
    * Goal(At(C<sub>1</sub>, JFK) &and; At(C<sub>2</sub>, SFO))
    * Action(Load(c, p, a),
    *   PRECOND: At(c, a) &and; At(p, a) &and; Cargo(c) &and; Plane(p) &and; Airport(a)
    *   EFFECT: &not; At(c, a) &and; In(c, p))
    * Action(Unload(c, p, a),
    *   PRECOND: In(c, p) &and; At(p, a) &and; Cargo(c) &and; Plane(p) &and; Airport(a)
    *   EFFECT: At(c, a) &and; &not; In(c, p))
    * Action(Fly(p, from, to),
    *   PRECOND: At(p, from) &and; Plane(p) &and; Airport(from) &and; Airport(to)
    *   EFFECT: &not; At(p, from) &and; At(p, to))
    * </pre>
    *
    * Figure 10.1 (3rd edition; 11.1 in the 4th edition): a PDDL description of an air cargo transportation planning
    * problem.
    */
  val airCargo: PlanningProblem = {
    val (c1, c2, p1, p2, sfo, jfk) =
      (Constant("C1"), Constant("C2"), Constant("P1"), Constant("P2"), Constant("SFO"), Constant("JFK"))
    val (c, p, a, from, to) = (Variable("c"), Variable("p"), Variable("a"), Variable("from"), Variable("to"))
    PlanningProblem(
      initial = Set(
        atom("At", c1, sfo),
        atom("At", c2, jfk),
        atom("At", p1, sfo),
        atom("At", p2, jfk),
        atom("Cargo", c1),
        atom("Cargo", c2),
        atom("Plane", p1),
        atom("Plane", p2),
        atom("Airport", jfk),
        atom("Airport", sfo)
      ),
      goal = List(pos("At", c1, jfk), pos("At", c2, sfo)),
      actions = List(
        ActionSchema(
          "Load",
          List(c, p, a),
          List(pos("At", c, a), pos("At", p, a), pos("Cargo", c), pos("Plane", p), pos("Airport", a)),
          List(neg("At", c, a), pos("In", c, p))
        ),
        ActionSchema(
          "Unload",
          List(c, p, a),
          List(pos("In", c, p), pos("At", p, a), pos("Cargo", c), pos("Plane", p), pos("Airport", a)),
          List(pos("At", c, a), neg("In", c, p))
        ),
        ActionSchema(
          "Fly",
          List(p, from, to),
          List(pos("At", p, from), pos("Plane", p), pos("Airport", from), pos("Airport", to)),
          List(neg("At", p, from), pos("At", p, to))
        )
      )
    )
  }

  /**
    * <pre>
    * Init(Tire(Flat) &and; Tire(Spare) &and; At(Flat, Axle) &and; At(Spare, Trunk))
    * Goal(At(Spare, Axle))
    * Action(Remove(obj, loc),
    *   PRECOND: At(obj, loc)
    *   EFFECT: &not; At(obj, loc) &and; At(obj, Ground))
    * Action(PutOn(t, Axle),
    *   PRECOND: Tire(t) &and; At(t, Ground) &and; &not; At(Flat, Axle) &and; &not; At(Spare, Axle)
    *   EFFECT: &not; At(t, Ground) &and; At(t, Axle))
    * Action(LeaveOvernight,
    *   PRECOND:
    *   EFFECT: &not; At(Spare, Ground) &and; &not; At(Spare, Axle) &and; &not; At(Spare, Trunk)
    *           &and; &not; At(Flat, Ground) &and; &not; At(Flat, Axle) &and; &not; At(Flat, Trunk))
    * </pre>
    *
    * Figure 10.2 (3rd edition; 11.2 in the 4th edition): the simple spare tire problem.
    */
  val spareTire: PlanningProblem = {
    val (flat, spare, axle, trunk, ground) =
      (Constant("Flat"), Constant("Spare"), Constant("Axle"), Constant("Trunk"), Constant("Ground"))
    val (obj, loc, t) = (Variable("obj"), Variable("loc"), Variable("t"))
    PlanningProblem(
      initial = Set(atom("Tire", flat), atom("Tire", spare), atom("At", flat, axle), atom("At", spare, trunk)),
      goal = List(pos("At", spare, axle)),
      actions = List(
        ActionSchema(
          "Remove",
          List(obj, loc),
          List(pos("At", obj, loc)),
          List(neg("At", obj, loc), pos("At", obj, ground))
        ),
        ActionSchema(
          "PutOn",
          List(t, axle),
          List(pos("Tire", t), pos("At", t, ground), neg("At", flat, axle), neg("At", spare, axle)),
          List(neg("At", t, ground), pos("At", t, axle))
        ),
        ActionSchema(
          "LeaveOvernight",
          Nil,
          Nil,
          for {
            tire  <- List(spare, flat)
            place <- List(ground, axle, trunk)
          } yield neg("At", tire, place)
        )
      )
    )
  }

  /**
    * <pre>
    * Init(On(A, Table) &and; On(B, Table) &and; On(C, A)
    *   &and; Block(A) &and; Block(B) &and; Block(C) &and; Clear(B) &and; Clear(C) &and; Clear(Table))
    * Goal(On(A, B) &and; On(B, C))
    * Action(Move(b, x, y),
    *   PRECOND: On(b, x) &and; Clear(b) &and; Clear(y) &and; Block(b) &and; Block(y) &and;
    *            (b &ne; x) &and; (b &ne; y) &and; (x &ne; y),
    *   EFFECT: On(b, y) &and; Clear(x) &and; &not; On(b, x) &and; &not; Clear(y))
    * Action(MoveToTable(b, x),
    *   PRECOND: On(b, x) &and; Clear(b) &and; Block(b) &and; Block(x),
    *   EFFECT: On(b, Table) &and; Clear(x) &and; &not; On(b, x))
    * </pre>
    *
    * Figure 10.3 (3rd edition; 11.4 in the 4th edition): a planning problem in the blocks world, building a
    * three-block tower. One solution is the sequence [MoveToTable(C, A), Move(B, Table, C), Move(A, Table, B)]. The
    * inequalities hold because the variables of a schema are bound to distinct objects.
    */
  val blocksWorld: PlanningProblem = {
    val (blockA, blockB, blockC, table) = (Constant("A"), Constant("B"), Constant("C"), Constant("Table"))
    val (b, x, y)                       = (Variable("b"), Variable("x"), Variable("y"))
    PlanningProblem(
      initial = Set(
        atom("On", blockA, table),
        atom("On", blockB, table),
        atom("On", blockC, blockA),
        atom("Block", blockA),
        atom("Block", blockB),
        atom("Block", blockC),
        atom("Clear", blockB),
        atom("Clear", blockC),
        atom("Clear", table)
      ),
      goal = List(pos("On", blockA, blockB), pos("On", blockB, blockC)),
      actions = List(
        ActionSchema(
          "Move",
          List(b, x, y),
          List(pos("On", b, x), pos("Clear", b), pos("Clear", y), pos("Block", b), pos("Block", y)),
          List(pos("On", b, y), pos("Clear", x), neg("On", b, x), neg("Clear", y))
        ),
        ActionSchema(
          "MoveToTable",
          List(b, x),
          List(pos("On", b, x), pos("Clear", b), pos("Block", b), pos("Block", x)),
          List(pos("On", b, table), pos("Clear", x), neg("On", b, x))
        )
      )
    )
  }
}
