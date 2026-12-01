package aima.core.learning.knowledge

/**
  * <pre>
  * function MINIMAL-CONSISTENT-DET(E, A) returns a set of attributes
  *   inputs: E, a set of examples
  *           A, a set of attributes, of size n
  *
  *   for i = 0 to n do
  *     for each subset A<sub>i</sub> of A of size i do
  *       if CONSISTENT-DET?(A<sub>i</sub>, E) then return A<sub>i</sub>
  *
  * function CONSISTENT-DET?(A, E) returns a truth value
  *   inputs: A, a set of attributes
  *           E, a set of examples
  *   local variables: H, a hash table
  *
  *   for each example e in E do
  *     if some example in H has the same values as e for the attributes A
  *       but a different classification then return false
  *     store the class of e in H, indexed by the values for attributes A of the example e
  *   return true
  * </pre>
  *
  * Figure 19.8 (3rd edition; not in the 4th edition).
  *
  * An example maps every attribute, the target included, to its value; the target may take any number of values.
  * The result is None when even all the attributes do not determine the target.
  *
  * @author Donato Meoli
  */
object MinimalConsistentDet {

  def apply(examples: List[Map[String, String]], attributes: List[String], target: String): Option[Set[String]] =
    (0 to attributes.size).iterator
      .flatMap(i => if (i == 0) Iterator(List.empty[String]) else attributes.distinct.combinations(i))
      .find(consistentDet(_, examples, target))
      .map(_.toSet)

  def consistentDet(a: List[String], examples: List[Map[String, String]], target: String): Boolean =
    examples.groupMap(e => a.map(e.get))(_.get(target)).values.forall(_.distinct.size <= 1)
}
