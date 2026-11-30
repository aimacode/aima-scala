package aima.core.environment.vacuum

import aima.core.agent.RandomAgentProgram

import scala.util.Random

/** The random agent of the vacuum world (section 2.4 of the 3rd and 4th edition), as aima-python's
  * RandomVacuumAgent: it moves left or right, sucks or does nothing at random.
  *
  * @author Donato Meoli
  */
class RandomVacuumAgentProgram(random: Random)
    extends RandomAgentProgram[VacuumPercept, VacuumAction](
      List(RightMoveAction, LeftMoveAction, Suck, NoAction),
      random
    )
