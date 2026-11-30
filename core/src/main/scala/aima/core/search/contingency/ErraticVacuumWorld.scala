package aima.core.search.contingency

/** The erratic vacuum world (section 4.3.1 of the 3rd edition, 4.3.1 of the 4th), as aima-python's vacuum_world: in
  * the two-square vacuum world, Suck on a dirty square cleans it and sometimes the adjacent square too, and Suck on a
  * clean square sometimes deposits dirt on it. Its AND-OR search problem has the eight states of figure 4.9,
  * numbered as there, and the goal is both squares clean.
  *
  * @author Donato Meoli
  */
object ErraticVacuumWorld {

  sealed trait Location
  case object A extends Location
  case object B extends Location

  sealed trait Status
  case object Dirty extends Status
  case object Clean extends Status

  sealed trait VacuumAction
  case object MoveLeft  extends VacuumAction
  case object Suck      extends VacuumAction
  case object MoveRight extends VacuumAction

  /** The location of the agent and the status of the squares A and B. */
  final case class VacuumState(location: Location, a: Status, b: Status)

  /** The states of figure 4.9: 1 and 2 both dirty, 3 and 4 only A dirty, 5 and 6 only B dirty, 7 and 8 both clean,
    * with the agent in A in the odd states and in B in the even ones.
    */
  val states: Map[Int, VacuumState] = Map(
    1 -> VacuumState(A, Dirty, Dirty),
    2 -> VacuumState(B, Dirty, Dirty),
    3 -> VacuumState(A, Dirty, Clean),
    4 -> VacuumState(B, Dirty, Clean),
    5 -> VacuumState(A, Clean, Dirty),
    6 -> VacuumState(B, Clean, Dirty),
    7 -> VacuumState(A, Clean, Clean),
    8 -> VacuumState(B, Clean, Clean)
  )

  val allActions: List[VacuumAction] = List(MoveLeft, Suck, MoveRight)

  /** The set of states that an action can lead to (the function RESULTS of the book). */
  def results(s: VacuumState, action: VacuumAction): List[VacuumState] = action match {
    case MoveLeft  => List(s.copy(location = A))
    case MoveRight => List(s.copy(location = B))
    case Suck =>
      s match {
        case VacuumState(A, Clean, _)     => List(s, s.copy(a = Dirty))
        case VacuumState(B, _, Clean)     => List(s, s.copy(b = Dirty))
        case VacuumState(A, Dirty, Dirty) => List(s.copy(a = Clean), s.copy(a = Clean, b = Clean))
        case VacuumState(B, Dirty, Dirty) => List(s.copy(b = Clean), s.copy(a = Clean, b = Clean))
        case VacuumState(A, Dirty, Clean) => List(s.copy(a = Clean))
        case VacuumState(B, Clean, Dirty) => List(s.copy(b = Clean))
      }
  }

  final class ErraticVacuumProblem(initial: VacuumState) extends NondeterministicProblem[VacuumAction, VacuumState] {
    def initialState(): VacuumState                                         = initial
    def actions(s: VacuumState): List[VacuumAction]                         = allActions
    def results(s: VacuumState, a: VacuumAction): List[VacuumState]         = ErraticVacuumWorld.results(s, a)
    def isGoalState(s: VacuumState): Boolean                                = s.a == Clean && s.b == Clean
    def stepCost(s: VacuumState, a: VacuumAction, childPrime: VacuumState): Double = 1.0
  }
}
