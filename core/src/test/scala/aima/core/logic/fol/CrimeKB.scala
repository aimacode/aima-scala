package aima.core.logic.fol

/**
  * The crime knowledge base of section 9.3.1 ("The law says that it is a crime for an American to sell weapons to
  * hostile nations..."), whose proof trees are in figures 9.4 and 9.7, and the sentences of section 9.2.2.
  *
  * @author Donato Meoli
  */
object CrimeKB {
  def atom(name: String, args: Term*): Predicate = Predicate(name, args.toList)

  val x: Variable = Variable("x")
  val y: Variable = Variable("y")
  val z: Variable = Variable("z")

  val West: Constant    = Constant("West")
  val Nono: Constant    = Constant("Nono")
  val M1: Constant      = Constant("M1")
  val America: Constant = Constant("America")

  val kb: List[DefiniteClause] = List(
    DefiniteClause(
      List(atom("American", x), atom("Weapon", y), atom("Sells", x, y, z), atom("Hostile", z)),
      atom("Criminal", x)
    ),
    DefiniteClause.fact(atom("Owns", Nono, M1)),
    DefiniteClause.fact(atom("Missile", M1)),
    DefiniteClause(List(atom("Missile", x), atom("Owns", Nono, x)), atom("Sells", West, x, Nono)),
    DefiniteClause(List(atom("Missile", x)), atom("Weapon", x)),
    DefiniteClause(List(atom("Enemy", x, America)), atom("Hostile", x)),
    DefiniteClause.fact(atom("American", West)),
    DefiniteClause.fact(atom("Enemy", Nono, America))
  )

  val John: Constant      = Constant("John")
  val Jane: Constant      = Constant("Jane")
  val Bill: Constant      = Constant("Bill")
  val Elizabeth: Constant = Constant("Elizabeth")

  def knows(a: Term, b: Term): Predicate = atom("Knows", a, b)
  def mother(a: Term): Term              = Function("Mother", List(a))
}
