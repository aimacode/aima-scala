package aima.core.logic

package object fol {

  /** A substitution &theta;: a set of bindings {var/term}. */
  type Substitution = Map[aima.core.logic.fol.Variable, aima.core.logic.fol.Term]
}
