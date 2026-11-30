package aima.core.learning

/** Knowledge in learning: the attribute-based hypotheses of current-best and version-space learning, minimal
  * consistent determinations and the first-order rules learned by FOIL.
  *
  * Chapter 19 of the 3rd edition (not in the 4th edition).
  */
package object knowledge {

  /** A conjunction of tests on the attributes of an example, at most one test per attribute. */
  type Conjunction = Map[String, ValueTest]

  /** A hypothesis in disjunctive normal form: it predicts true for an example satisfying one of its conjunctions. */
  type Hypothesis = List[Conjunction]

  /** A binding of variables to constants, e.g., an example of FOIL. */
  type Substitution = Map[Variable, Constant]
}
