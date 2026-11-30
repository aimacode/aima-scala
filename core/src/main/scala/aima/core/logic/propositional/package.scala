package aima.core.logic

package object propositional {

  /** A (possibly partial) model: an assignment of truth values to proposition symbols. */
  type Model = Map[aima.core.logic.propositional.Symbol, Boolean]

  /** A clause: a disjunction of literals, represented by the set of its literals. */
  type Clause = Set[aima.core.logic.propositional.Literal]
}
