package aima.core.learning

import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class LearningFromExamplesSpec extends Specification {

  def accuracy[T](h: Vector[Double] => T, examples: List[(Vector[Double], T)]): Double =
    examples.count { case (x, t) => h(x) == t }.toDouble / examples.size

  "The k-nearest-neighbors classifier with k = 3" should {
    "classify the test flowers of aima-python with its mean boolean error distance" in {
      val knn = NearestNeighbors(Iris.examples, 3, NearestNeighbors.meanBooleanError)
      List(Vector(5.0, 3.0, 1.0, 0.1), Vector(6.0, 5.0, 3.0, 1.5), Vector(7.5, 4.0, 6.0, 2.0)).map(knn) must_==
        List("setosa", "versicolor", "virginica")
    }
    "classify typical flowers of the three classes with the Euclidean distance" in {
      val knn = NearestNeighbors(Iris.examples, 3)
      List(Vector(5.0, 3.0, 1.0, 0.1), Vector(6.0, 3.0, 4.0, 1.1), Vector(7.5, 4.0, 6.0, 2.0)).map(knn) must_==
        List("setosa", "versicolor", "virginica")
    }
    "make 6 errors in leave-one-out cross-validation on the iris data" in {
      val errors = Iris.examples.indices.count { i =>
        val (x, t) = Iris.examples(i)
        NearestNeighbors(Iris.examples.take(i) ++ Iris.examples.drop(i + 1), 3).apply(x) != t
      }
      errors must_== 6
    }
    "measure distances with the Minkowski family" in {
      val (x, y) = (Vector(0.0, 0.0), Vector(3.0, 4.0))
      (NearestNeighbors.euclidean(x, y) must beCloseTo(5.0, 1e-12)) and
        (NearestNeighbors.manhattan(x, y) must beCloseTo(7.0, 1e-12)) and
        (NearestNeighbors.minkowski(2.0)(x, y) must beCloseTo(5.0, 1e-12))
    }
  }

  "The ensembles" should {
    "find the weighted mode b of abbaa with weights 1, 2, 3, 1, 2" in {
      Ensembles.weightedMode(List('a', 'b', 'b', 'a', 'a'), List(1.0, 2.0, 3.0, 1.0, 2.0)) must_== 'b'
    }
    "replicate A, B, C with weights 1, 2, 1 as A, B, B, C" in {
      Ensembles.weightedReplicate(List("A", "B", "C"), List(1.0, 2.0, 1.0), 4, new Random(1L)) must_==
        List("A", "B", "B", "C")
    }
    "make the plurality learner predict the most common target, No for the conjunction of A and B" in {
      val h = Ensembles.pluralityLearner(LearningData.conjunction)
      LearningData.conjunction.examples.map(h).distinct must_== List("No")
    }
    "vote with the majority of the learners" in {
      val ensemble = Ensembles.ensembleLearner(
        List(_ => _ => "Yes", Ensembles.pluralityLearner, Ensembles.pluralityLearner)
      )
      ensemble(LearningData.conjunction)(Map.empty) must_== "No"
    }
    "learn the conjunction of A and B with a random forest of bagged trees" in {
      val data = LearningData.conjunction
      (DataSet.errorRate(Ensembles.randomForest(data, 11, new Random(2L), 1.0), data.examples, data.target) must_==
        0.0) and
        (DataSet.errorRate(Ensembles.randomForest(data, 101, new Random(3L)), data.examples, data.target) must
          beLessThanOrEqualTo(0.25))
    }
    "learn trees on subsets of the attributes with feature bagging" in {
      val trees = Ensembles.randomForestTrees(Restaurant.dataSet, 20, new Random(4L))
      trees.size must_== 20
    }
  }

  "Linear regression" should {
    val line = List(0.0, 0.25, 0.5, 0.75, 1.0).map(x => (Vector(x), 1.0 + 2.0 * x))

    "fit y = 1 + 2x exactly in closed form" in {
      val (w0, w1) = LinearRegression.univariate(line.map { case (x, y) => (x(0), y) })
      (w0 must beCloseTo(1.0, 1e-9)) and (w1 must beCloseTo(2.0, 1e-9))
    }
    "fit y = 1 + 2x by the normal equation and by gradient descent" in {
      val exact   = LinearRegression.normalEquation(line)
      val descent = LinearRegression.gradientDescent(line, 0.5, 2000, Vector(0.0, 0.0))
      (exact(0) must beCloseTo(1.0, 1e-9)) and (exact(1) must beCloseTo(2.0, 1e-9)) and
        (descent(0) must beCloseTo(1.0, 1e-6)) and (descent(1) must beCloseTo(2.0, 1e-6))
    }
    "fit a plane in two variables by the normal equation" in {
      val plane = for {
        a <- List(0.0, 1.0, 2.0)
        b <- List(0.0, 1.0, 3.0)
      } yield (Vector(a, b), 0.5 - a + 3.0 * b)
      LinearRegression.normalEquation(plane).zip(Vector(0.5, -1.0, 3.0)).forall {
        case (w, expected) => math.abs(w - expected) < 1e-9
      } must beTrue
    }
    "explain most of the variance of the petal width of the irises by their petal length" in {
      val petals = Iris.examples.map { case (x, _) => (Vector(x(2)), x(3)) }
      val w      = LinearRegression.normalEquation(petals)
      LinearRegression.r2Score(LinearRegression.predict(w, _), petals) must beCloseTo(0.927, 0.001)
    }
  }

  "The linear classifiers" should {
    val setosa = Iris.examples.map { case (x, t) => (x, if (t == "setosa") 1 else 0) }

    "separate the setosa irises from the others with the perceptron learning rule" in {
      val w = LinearClassifier.perceptron(setosa, 0.1, 3000)
      accuracy[Int](LinearClassifier.threshold(w, _), setosa) must_== 1.0
    }
    "learn an increasing logistic curve with logistic regression" in {
      val data = List((Vector(0.0), 0), (Vector(1.0), 0), (Vector(2.0), 1), (Vector(3.0), 1))
      val w    = LinearClassifier.logisticRegression(data, 0.5, 2000)
      val p    = data.map { case (x, _) => LinearClassifier.logistic(w, x) }
      (p.zip(p.tail).forall { case (a, b) => a < b } must beTrue) and
        (accuracy[Int](x => if (LinearClassifier.logistic(w, x) >= 0.5) 1 else 0, data) must_== 1.0)
    }
    "separate the setosa irises from the others with logistic regression" in {
      val w = LinearClassifier.logisticRegression(setosa, 0.1, 200)
      accuracy[Int](x => if (LinearClassifier.logistic(w, x) >= 0.5) 1 else 0, setosa) must_== 1.0
    }
  }

  "The support vector machine" should {
    val svm = SupportVectorMachine.multiclass(Iris.examples, new Random(5L))

    "classify the test flowers of aima-python by one-versus-one voting" in {
      val tests = List(
        Vector(5.0, 3.1, 0.9, 0.1) -> "setosa",
        Vector(5.1, 3.5, 1.0, 0.0) -> "setosa",
        Vector(4.9, 3.3, 1.1, 0.1) -> "setosa",
        Vector(6.0, 3.0, 4.0, 1.1) -> "versicolor",
        Vector(6.1, 2.2, 3.5, 1.0) -> "versicolor",
        Vector(5.9, 2.5, 3.3, 1.1) -> "versicolor",
        Vector(7.5, 4.1, 6.2, 2.3) -> "virginica",
        Vector(7.3, 4.0, 6.1, 2.4) -> "virginica",
        Vector(7.0, 3.3, 6.1, 2.5) -> "virginica"
      )
      accuracy(svm, tests) must_== 1.0
    }
    "classify the training irises with an accuracy above 0.95" in {
      accuracy(svm, Iris.examples) must beGreaterThan(0.95)
    }
    "find a maximum margin separator with few support vectors on separable points" in {
      val points  = List((Vector(0.0, 0.0), -1), (Vector(1.0, 0.0), -1), (Vector(3.0, 0.0), 1), (Vector(4.0, 1.0), 1))
      val machine = SupportVectorMachine.train(points, new Random(6L), c = 10.0)
      (points.forall { case (x, y) => machine.classify(x) == y } must beTrue) and
        (machine.score(Vector(2.0, 0.0)) must beCloseTo(0.0, 0.1))
    }
  }

  "Support vector regression" should {
    val line = (0 to 4).toList.map(i => (Vector(i.toDouble), 2.0 * i + 1.0))
    "fit the line y = 2x + 1 within the tube of half-width 0.1" in {
      val svr = SupportVectorRegression.train(line, c = 10.0, epsilon = 0.1)
      (line.forall { case (x, y) => math.abs(svr.predict(x) - y) <= 0.1 + 1e-6 } must beTrue) and
        (svr.predict(Vector(2.5)) must beCloseTo(6.0, 0.1 + 1e-6))
    }
    "have no support vectors, and predict 0, when the tube holds all the examples" in {
      val svr = SupportVectorRegression.train(line, c = 10.0, epsilon = 10.0)
      (svr.supportVectors must beEmpty) and (svr.predict(Vector(2.0)) must_== 0.0)
    }
    "fit the sine with the Gaussian kernel" in {
      val sine = (0 to 12).toList.map(i => (Vector(0.5 * i), math.sin(0.5 * i)))
      val svr  = SupportVectorRegression.train(sine, c = 10.0, epsilon = 0.05, kernel = SupportVectorMachine.rbfKernel(0.5))
      (sine.forall { case (x, y) => math.abs(svr.predict(x) - y) <= 0.05 + 1e-6 } must beTrue) and
        (svr.predict(Vector(1.25)) must beCloseTo(math.sin(1.25), 0.1))
    }
  }
}
