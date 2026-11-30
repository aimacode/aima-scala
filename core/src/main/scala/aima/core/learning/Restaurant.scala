package aima.core.learning

/** The 12 examples of the restaurant domain: whether to wait for a table, given 10 attributes of the situation.
  *
  * Figure 18.3 (3rd edition; 19.2 in the 4th edition).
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

  // x1, ..., x12: the 10 attributes in the order above, then WillWait
  private val rows: List[List[String]] = List(
    List("Yes", "No", "No", "Yes", "Some", "$$$", "No", "Yes", "French", "0-10", "Yes"),
    List("Yes", "No", "No", "Yes", "Full", "$", "No", "No", "Thai", "30-60", "No"),
    List("No", "Yes", "No", "No", "Some", "$", "No", "No", "Burger", "0-10", "Yes"),
    List("Yes", "No", "Yes", "Yes", "Full", "$", "No", "No", "Thai", "10-30", "Yes"),
    List("Yes", "No", "Yes", "No", "Full", "$$$", "No", "Yes", "French", ">60", "No"),
    List("No", "Yes", "No", "Yes", "Some", "$$", "Yes", "Yes", "Italian", "0-10", "Yes"),
    List("No", "Yes", "No", "No", "None", "$", "Yes", "No", "Burger", "0-10", "No"),
    List("No", "No", "No", "Yes", "Some", "$$", "Yes", "Yes", "Thai", "0-10", "Yes"),
    List("No", "Yes", "Yes", "No", "Full", "$", "Yes", "No", "Burger", ">60", "No"),
    List("Yes", "Yes", "Yes", "Yes", "Full", "$$$", "No", "Yes", "Italian", "10-30", "No"),
    List("No", "No", "No", "No", "None", "$", "No", "No", "Thai", "0-10", "No"),
    List("Yes", "Yes", "Yes", "Yes", "Full", "$", "No", "No", "Burger", "30-60", "Yes")
  )

  val examples: List[DataSet.Example] = rows.map(row => (attributes :+ target).zip(row).toMap)

  val dataSet: DataSet = DataSet(examples, attributes, target)
}
