package aima.core.learning

import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

/**
 * @author Donato Meoli
 */
class ProbabilisticLearningSpec extends Specification {

  "The statistics of the iris classes" should {
    val stats = NaiveBayes.statistics(Iris.examples)

    "give the means 5.006, 5.936 and 6.588 of the sepal length" in {
      (stats("setosa").means(0) must beCloseTo(5.006, 0.0005)) and
        (stats("versicolor").means(0) must beCloseTo(5.936, 0.0005)) and
        (stats("virginica").means(0) must beCloseTo(6.588, 0.0005))
    }
    "give the sample standard deviations 0.352, 0.516 and 0.636 of the sepal length" in {
      (stats("setosa").deviations(0) must beCloseTo(0.352, 0.0005)) and
        (stats("versicolor").deviations(0) must beCloseTo(0.516, 0.0005)) and
        (stats("virginica").deviations(0) must beCloseTo(0.636, 0.0005))
    }
  }

  "The naive Bayes classifiers" should {
    "classify the test flowers of aima-python from the discrete values of the measurements" in {
      def discrete(x: Vector[Double]): DataSet.Example =
        List("SepalLength", "SepalWidth", "PetalLength", "PetalWidth").zip(x.map(_.toString)).toMap
      val dataSet = DataSet(
        Iris.examples.map { case (x, c) => discrete(x).updated("Class", c) },
        List("SepalLength", "SepalWidth", "PetalLength", "PetalWidth"),
        "Class"
      )
      val h = NaiveBayes.discrete(dataSet)
      List(Vector(5.0, 3.0, 1.0, 0.1), Vector(6.0, 3.0, 4.0, 1.1), Vector(7.7, 3.0, 6.0, 2.0)).map(x => h(discrete(x))) must_==
        List("setosa", "versicolor", "virginica")
    }
    "classify the test flowers of aima-python with Gaussian densities" in {
      val h = NaiveBayes.continuous(Iris.examples)
      List(Vector(5.0, 3.0, 1.0, 0.1), Vector(6.0, 5.0, 3.0, 1.5), Vector(7.0, 3.0, 6.5, 2.0)).map(h) must_==
        List("setosa", "versicolor", "virginica")
    }
    "classify 144 of the 150 training irises with Gaussian densities" in {
      val h = NaiveBayes.continuous(Iris.examples)
      Iris.examples.count { case (x, c) => h(x) == c } must_== 144
    }
    "fit the restaurant examples with the discrete classifier" in {
      val h = NaiveBayes.discrete(Restaurant.dataSet)
      DataSet.errorRate(h, Restaurant.examples, Restaurant.target) must beLessThan(0.25)
    }
    "estimate by maximum likelihood with the pseudocount 0, a value never seen with a class ruling it out" in {
      val dataSet = DataSet(
        List(Map("A" -> "a", "C" -> "yes"), Map("A" -> "a", "C" -> "yes"), Map("A" -> "b", "C" -> "no")),
        List("A"),
        "C"
      )
      // add-one smoothing: P(yes) P(b | yes) = 3/5 * 1/4 against P(no) P(b | no) = 2/5 * 2/3
      NaiveBayes.discrete(dataSet)(Map("A" -> "b")) must_== "no"
      NaiveBayes.discrete(dataSet, pseudocount = 0)(Map("A" -> "b")) must_== "no"
      NaiveBayes.discrete(dataSet, pseudocount = 0)(Map("A" -> "a")) must_== "yes"
      // a value never seen in the data set gives probability 0 to every class: the tie goes to the first class given
      NaiveBayes.discrete(dataSet, pseudocount = 0, classes = List("no", "yes"))(Map("A" -> "c")) must_== "no"
      NaiveBayes.discrete(dataSet, pseudocount = 0)(Map("A" -> "c")) must_== "yes"
    }
    "classify sequences of letters with the distributions of three classes" in {
      def counts(text: String): Char => Double = {
        val frequencies = text.toList.groupMapReduce(identity)(_ => 1)(_ + _)
        c => frequencies.getOrElse(c, 0).toDouble / text.length
      }
      val h = NaiveBayes.simple(
        List(
          ("First", 0.5, counts("a" * 50 + "b" * 30 + "c" * 15)),
          ("Second", 0.3, counts("a" * 30 + "b" * 45 + "c" * 20)),
          ("Third", 0.2, counts("a" * 20 + "b" * 20 + "c" * 35))
        )
      )
      List("aab", "bb", "ccbcc").map(h(_)) must_== List("First", "Second", "Third")
    }
  }

  "EM for a mixture of two Gaussians" should {
    val random = new Random(42L)
    val points = Vector.fill(100)(Vector(random.nextGaussian(), random.nextGaussian())) ++
      Vector.fill(100)(Vector(10.0 + random.nextGaussian(), 10.0 + random.nextGaussian()))
    val model = ExpectationMaximization.gaussianMixture(points, 2, new Random(7L))

    "recover the centers (0, 0) and (10, 10) of the two clusters" in {
      val means = model.means.sortBy(_(0))
      (means(0).forall(m => math.abs(m) < 0.5) must beTrue) and
        (means(1).forall(m => math.abs(m - 10.0) < 0.5) must beTrue)
    }
    "give the two components weights close to 0.5 that sum to 1" in {
      (model.weights.sum must beCloseTo(1.0, 1e-9)) and (model.weights.forall(w => math.abs(w - 0.5) < 0.1) must beTrue)
    }
    "assign each point to the component of its cluster" in {
      val labels = model.responsibilities.map(r => r.indices.maxBy(r))
      (labels.take(100).distinct.size must_== 1) and (labels.drop(100).distinct.size must_== 1) and
        (labels.head must_!= labels.last)
    }
  }

  "EM for the bags of candy" should {
    "recover the bags with feature probabilities 0.8 and 0.3 and equal priors" in {
      val random = new Random(42L)
      def bag(p: Double): Vector[Vector[Int]] = Vector.fill(1000)(Vector.fill(3)(if (random.nextDouble() < p) 1 else 0))
      val candies    = bag(0.8) ++ bag(0.3)
      val model      = ExpectationMaximization.naiveBayes(candies, 2, new Random(3L))
      val components = model.probabilities.sortBy(_.sum)
      (components(0).forall(p => math.abs(p - 0.3) < 0.1) must beTrue) and
        (components(1).forall(p => math.abs(p - 0.8) < 0.1) must beTrue) and
        (model.weights.sum must beCloseTo(1.0, 1e-9)) and (model.weights.forall(w => math.abs(w - 0.5) < 0.1) must beTrue)
    }
  }

  "The determinant" should {
    "be -2 for [[1, 2], [3, 4]] and 24 for a triangular matrix" in {
      (ExpectationMaximization.determinant(Vector(Vector(1.0, 2.0), Vector(3.0, 4.0))) must beCloseTo(-2.0, 1e-9)) and
        (ExpectationMaximization.determinant(
          Vector(Vector(2.0, 1.0, 5.0), Vector(0.0, 3.0, 7.0), Vector(0.0, 0.0, 4.0))
        ) must beCloseTo(24.0, 1e-9))
    }
  }
}
