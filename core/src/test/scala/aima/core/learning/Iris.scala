package aima.core.learning

import aima.data.AimaTestData

/** Fisher's iris data set, read from the iris.csv of aima-data: 150 flowers, 50 for each of the classes setosa,
  * versicolor and virginica, with their sepal length, sepal width, petal length and petal width in centimeters.
  *
  * @author Donato Meoli
  */
object Iris {

  val classes: List[String] = List("setosa", "versicolor", "virginica")

  /** The examples as (measurements, class) pairs, in the order of the file. */
  val examples: List[(Vector[Double], String)] =
    AimaTestData.iris.split("\n").toList.map(_.trim).filter(_.nonEmpty).map { line =>
      val fields = line.split(",").toVector
      (fields.init.map(_.toDouble), fields.last)
    }

  /** The examples with the class as its index in [[classes]]. */
  val numbered: List[(Vector[Double], Int)] = examples.map { case (x, c) => (x, classes.indexOf(c)) }
}
