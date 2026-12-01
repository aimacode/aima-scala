package aima.core.learning

import aima.data.AimaData

/** The 12 examples of the restaurant domain: whether to wait for a table, given 10 attributes of the situation,
  * read from the restaurant.csv of aima-data.
  *
  * Figure 18.3 (3rd edition; 19.2 in the 4th edition).
  *
  * @author Donato Meoli
  */
object Restaurant {

  val attributes: List[String] = List(
    "Alternate",
    "Bar",
    "Fri/Sat",
    "Hungry",
    "Patrons",
    "Price",
    "Raining",
    "Reservation",
    "Type",
    "WaitEstimate"
  )

  val target: String = "WillWait"

  // x1, ..., x12, one per line of restaurant.csv: the 10 attributes in the order above, then WillWait
  private val rows: List[List[String]] =
    AimaData.restaurant.split("\n").toList.filter(_.trim.nonEmpty).map(_.split(",").toList.map(_.trim))

  val examples: List[DataSet.Example] = rows.map(row => (attributes :+ target).zip(row).toMap)

  val dataSet: DataSet = DataSet(examples, attributes, target)
}
