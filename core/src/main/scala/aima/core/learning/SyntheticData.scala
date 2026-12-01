package aima.core.learning

import scala.util.Random

/** The decision tree for deciding whether to wait for a table of figure 18.2 (3rd edition; 19.3 in the 4th
  * edition), and the synthetic data sets of aima-python: restaurant examples labeled by that tree, and the
  * majority, parity and xor problems on random bits.
  *
  * @author Donato Meoli
  */
object SyntheticData {

  private def fork(attribute: String, branches: (String, DecisionTree)*): DecisionTree =
    DecisionFork(attribute, branches.toMap, "No")

  private def leaf(value: String): DecisionTree = DecisionLeaf(value)

  /** The tree of figure 18.2 (3rd edition; 19.3 in the 4th edition), `waiting_decision_tree` in aima-python. */
  val waitingDecisionTree: DecisionTree = fork(
    "Patrons",
    "None" -> leaf("No"),
    "Some" -> leaf("Yes"),
    "Full" -> fork(
      "WaitEstimate",
      ">60"  -> leaf("No"),
      "0-10" -> leaf("Yes"),
      "30-60" -> fork(
        "Alternate",
        "No"  -> fork("Reservation", "Yes" -> leaf("Yes"), "No" -> fork("Bar", "No" -> leaf("No"), "Yes" -> leaf("Yes"))),
        "Yes" -> fork("Fri/Sat", "No" -> leaf("No"), "Yes" -> leaf("Yes"))
      ),
      "10-30" -> fork(
        "Hungry",
        "No" -> leaf("Yes"),
        "Yes" -> fork(
          "Alternate",
          "No"  -> leaf("Yes"),
          "Yes" -> fork("Raining", "No" -> leaf("No"), "Yes" -> leaf("Yes"))
        )
      )
    )
  )

  /** n restaurant examples, each attribute with a value drawn uniformly among those of figure 18.3 (3rd edition;
    * 19.2 in the 4th edition), labeled by the waiting decision tree (`SyntheticRestaurant` in aima-python).
    */
  def syntheticRestaurant(n: Int, random: Random): DataSet = {
    val values = Restaurant.attributes.map(a => (a, Restaurant.dataSet.values(a)))
    val examples = List.fill(n) {
      val example = values.map { case (a, vs) => (a, vs(random.nextInt(vs.size))) }.toMap
      example.updated(Restaurant.target, waitingDecisionTree.classify(example))
    }
    DataSet(examples, Restaurant.attributes, Restaurant.target)
  }

  /** n examples of k random bits, the attributes "1", ..., "k", whose target is f of the bits. */
  private def bits(k: Int, n: Int, random: Random, f: List[Int] => Boolean): DataSet = {
    val attributes = (1 to k).toList.map(_.toString)
    val examples = List.fill(n) {
      val b = List.fill(k)(random.nextInt(2))
      attributes.zip(b.map(_.toString)).toMap.updated("Target", if (f(b)) "1" else "0")
    }
    DataSet(examples, attributes, "Target")
  }

  /** The majority problem: the target is 1 if more than half of the k bits are 1 (`Majority` in aima-python). */
  def majority(k: Int, n: Int, random: Random): DataSet = bits(k, n, random, b => 2 * b.sum > k)

  /** The parity problem: the target is 1 if an odd number of the k bits are 1 (`Parity` in aima-python). */
  def parity(k: Int, n: Int, random: Random): DataSet = bits(k, n, random, b => b.sum % 2 == 1)

  /** The xor of 2 bits (`Xor` in aima-python). */
  def xor(n: Int, random: Random): DataSet = parity(2, n, random)
}
