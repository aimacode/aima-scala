package aima.core

package object planning {

  /**
    * A state of a planning problem: the ground atoms that hold in it, all the others being false (the
    * closed-world assumption of section 10.1).
    */
  type State = Set[aima.core.logic.fol.Predicate]
}
