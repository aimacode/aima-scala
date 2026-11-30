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

  /**
    * A blocks world over the given blocks, from any initial state to any goal (aima-python's blocks_world): the
    * actions of figure 10.3, whose static preconditions Block(b), Block(x) and Block(y) hold for the given blocks.
    */
  def blocksWorldOf(initial: State, goal: List[Literal], blocks: List[Constant]): PlanningProblem = {
    val table     = Constant("Table")
    val (b, x, y) = (Variable("b"), Variable("x"), Variable("y"))
    PlanningProblem(
      initial = initial ++ blocks.map(atom("Block", _)),
      goal = goal,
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

  /**
    * THREE-BLOCK-TOWER (aima-python's three_block_tower): the problem of figure 10.3 (3rd edition; 11.4 in the 4th
    * edition), also known as the Sussman anomaly, built by [[blocksWorldOf]]: from C on A, with A and B on the table,
    * to A on B on C. Its only plan of three steps is [MoveToTable(C, A), Move(B, Table, C), Move(A, Table, B)].
    */
  val threeBlockTower: PlanningProblem = {
    val (blockA, blockB, blockC, table) = (Constant("A"), Constant("B"), Constant("C"), Constant("Table"))
    blocksWorldOf(
      initial = Set(
        atom("On", blockA, table),
        atom("On", blockB, table),
        atom("On", blockC, blockA),
        atom("Clear", blockB),
        atom("Clear", blockC)
      ),
      goal = List(pos("On", blockA, blockB), pos("On", blockB, blockC)),
      blocks = List(blockA, blockB, blockC)
    )
  }

  /**
    * <pre>
    * Init(Have(Cake))
    * Goal(Have(Cake) &and; Eaten(Cake))
    * Action(Eat(Cake)
    *   PRECOND: Have(Cake)
    *   EFFECT: &not; Have(Cake) &and; Eaten(Cake))
    * Action(Bake(Cake)
    *   PRECOND: &not; Have(Cake)
    *   EFFECT: Have(Cake))
    * </pre>
    *
    * Figure 10.7 (3rd edition; not in the 4th edition): the "have cake and eat cake too" problem.
    */
  val haveCakeAndEatCakeToo: PlanningProblem = {
    val cake = Constant("Cake")
    PlanningProblem(
      initial = Set(atom("Have", cake)),
      goal = List(pos("Have", cake), pos("Eaten", cake)),
      actions = List(
        ActionSchema("Eat", List(cake), List(pos("Have", cake)), List(neg("Have", cake), pos("Eaten", cake))),
        ActionSchema("Bake", List(cake), List(neg("Have", cake)), List(pos("Have", cake)))
      )
    )
  }

  /**
    * A simpler blocks world without a table object (aima-python's simple_blocks_world): from A on B, with B and C
    * on the table, to C on B on A. One solution is [ToTable(A, B), FromTable(B, A), FromTable(C, B)].
    */
  val simpleBlocksWorld: PlanningProblem = {
    val (blockA, blockB, blockC) = (Constant("A"), Constant("B"), Constant("C"))
    val (x, y)                   = (Variable("x"), Variable("y"))
    PlanningProblem(
      initial = Set(
        atom("On", blockA, blockB),
        atom("Clear", blockA),
        atom("OnTable", blockB),
        atom("OnTable", blockC),
        atom("Clear", blockC)
      ),
      goal = List(pos("On", blockB, blockA), pos("On", blockC, blockB)),
      actions = List(
        ActionSchema(
          "ToTable",
          List(x, y),
          List(pos("On", x, y), pos("Clear", x)),
          List(neg("On", x, y), pos("Clear", y), pos("OnTable", x))
        ),
        ActionSchema(
          "FromTable",
          List(y, x),
          List(pos("OnTable", y), pos("Clear", y), pos("Clear", x)),
          List(neg("OnTable", y), neg("Clear", x), pos("On", y, x))
        )
      )
    )
  }

  /**
    * The shopping problem of aima-python (shopping_problem): buy milk and bananas at the supermarket and a drill at
    * the hardware store, starting from home. The typing predicates Place, Store and Item are static atoms of the
    * initial state.
    */
  val shopping: PlanningProblem = {
    val (home, sm, hw)        = (Constant("Home"), Constant("SM"), Constant("HW"))
    val (milk, banana, drill) = (Constant("Milk"), Constant("Banana"), Constant("Drill"))
    val (x, y, store)         = (Variable("x"), Variable("y"), Variable("store"))
    PlanningProblem(
      initial = Set(
        atom("At", home),
        atom("Sells", sm, milk),
        atom("Sells", sm, banana),
        atom("Sells", hw, drill)
      ) ++ List(home, sm, hw).map(atom("Place", _)) ++ List(sm, hw).map(atom("Store", _)) ++
        List(milk, banana, drill).map(atom("Item", _)),
      goal = List(pos("Have", milk), pos("Have", banana), pos("Have", drill)),
      actions = List(
        ActionSchema(
          "Buy",
          List(x, store),
          List(pos("At", store), pos("Sells", store, x), pos("Store", store), pos("Item", x)),
          List(pos("Have", x))
        ),
        ActionSchema(
          "Go",
          List(x, y),
          List(pos("At", x), pos("Place", x), pos("Place", y)),
          List(pos("At", y), neg("At", x))
        )
      )
    )
  }

  /**
    * Putting on socks and shoes (aima-python's socks_and_shoes), the classic example of partial-order planning: each
    * shoe goes on after its sock, and the two feet are independent.
    */
  val socksAndShoes: PlanningProblem = PlanningProblem(
    initial = Set.empty,
    goal = List(pos("RightShoeOn"), pos("LeftShoeOn")),
    actions = List(
      ActionSchema("RightShoe", Nil, List(pos("RightSockOn")), List(pos("RightShoeOn"))),
      ActionSchema("RightSock", Nil, Nil, List(pos("RightSockOn"))),
      ActionSchema("LeftShoe", Nil, List(pos("LeftSockOn")), List(pos("LeftShoeOn"))),
      ActionSchema("LeftSock", Nil, Nil, List(pos("LeftSockOn")))
    )
  )
}
