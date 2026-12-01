package aima.core.learning

/** A data set for the tests: the 16 combinations of four binary attributes, each twice, with target the
  * conjunction of A and B.
  *
  * @author Donato Meoli
  */
object LearningData {
  val attributes: List[String] = List("A", "B", "C", "D")

  val conjunction: DataSet = {
    val combinations = attributes.foldLeft(List(Map.empty[String, String])) { (partial, attribute) =>
      for {
        example <- partial
        value   <- List("0", "1")
      } yield example.updated(attribute, value)
    }
    val examples = (combinations ++ combinations).map { e =>
      e.updated("T", if (e("A") == "1" && e("B") == "1") "Yes" else "No")
    }
    DataSet(examples, attributes, "T")
  }
}
