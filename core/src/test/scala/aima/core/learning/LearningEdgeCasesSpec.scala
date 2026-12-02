package aima.core.learning

import aima.core.learning.DataSet.Example
import aima.core.learning.knowledge._
import org.specs2.mutable.Specification

import scala.util.Random

/** The edge cases of learning from examples: no examples or a single one, a single class, no attributes, ties,
  * inconsistent examples, weights of 0 and no epochs.
  *
  * @author Donato Meoli
  */
class LearningEdgeCasesSpec extends Specification {

  def example(pairs: (String, String)*): Example = pairs.toMap

  val one: DataSet = DataSet(List(example("A" -> "a", "T" -> "yes")), List("A"), "T")

  // A splits the examples first (on a tie of the information gain, the first attribute wins); among those with
  // A = a no example has B = r, which only the examples with A = b have
  val branching: DataSet = DataSet(
    List(
      example("A" -> "a", "B" -> "p", "T" -> "yes"),
      example("A" -> "a", "B" -> "p", "T" -> "yes"),
      example("A" -> "a", "B" -> "q", "T" -> "no"),
      example("A" -> "b", "B" -> "r", "T" -> "no"),
      example("A" -> "b", "B" -> "p", "T" -> "no"),
      example("A" -> "b", "B" -> "q", "T" -> "no")
    ),
    List("A", "B"),
    "T"
  )

  "A data set" should {
    "have no values and no error without examples, and the values of its only example" in {
      val empty = DataSet(Nil, List("A"), "T")
      (empty.targetValues must beEmpty) and (DataSet.errorRate(_ => "yes", Nil, "T") must_== 0.0) and
        (one.values("A") must_== List("a")) and (one.targetValues must_== List("yes"))
    }
    "keep in a subset of its examples the values that the subset misses" in {
      val subset = branching.withExamples(branching.examples.filter(_("A") == "a"))
      (subset.values("B") must_== List("p", "q", "r")) and (subset.values("A") must_== List("a", "b")) and
        (branching.withExamples(Nil).targetValues must_== List("yes", "no")) and
        (DecisionTreeLearning(subset, new Random(3L)).classify(example("A" -> "a", "B" -> "r")) must_== "yes")
    }
  }

  "Decision tree learning" should {
    "give a branch without examples the plurality value of its parent's examples" in {
      DecisionTreeLearning(branching, new Random(1L)).classify(example("A" -> "a", "B" -> "r")) must_== "yes"
    }
    "return the plurality value when there are no attributes to test" in {
      val noAttributes = branching.copy(attributes = Nil)
      DecisionTreeLearning(noAttributes, new Random(2L)).classify(example("A" -> "a")) must_== "no"
    }
    "break a tie of the plurality value at random" in {
      val tied = DataSet(List(example("T" -> "yes"), example("T" -> "no")), Nil, "T")
      val random = new Random(19L)
      List.fill(20)(DecisionTreeLearning(tied, random).classify(example())).toSet must_==
        Set("yes", "no")
    }
  }

  "Model selection" should {
    // the learner of trees of depth at most size
    val learner: ModelSelection.Learner = (size, dataSet) => DecisionTreeLearning(dataSet, new Random(3L), size).classify
    val constant = DataSet(List.fill(8)(example("A" -> "a", "T" -> "yes")), List("A"), "T")
    "choose the only size allowed" in {
      ModelSelection(learner, branching, 2, new Random(4L), maxSize = 1).size must_== 1
    }
    "choose the smallest of the sizes of the same error" in {
      val selected = ModelSelection(learner, constant, 2, new Random(5L), maxSize = 3)
      (selected.size must_== 1) and (selected.errorRate must_== 0.0)
    }
  }

  "Decision list learning" should {
    "classify its only example" in {
      DecisionListLearning(one, 1).map(_.classify(one.examples.head)) must beSome("yes")
    }
  }

  "AdaBoost" should {
    "classify every example with a learner that makes no error, whose error is kept at epsilon" in {
      val perfect: AdaBoost.WeightedLearner = (dataSet, _) => (e: Example) => e(dataSet.target)
      val h                                 = AdaBoost(branching, perfect, 3)
      branching.examples.forall(e => h(e) == e("T")) must beTrue
    }
  }

  "The ensembles" should {
    "take the first of the values of the same count or weight" in {
      (Ensembles.mode(List("a", "b")) must_== "a") and (Ensembles.weightedMode(List("b", "a"), List(1.0, 1.0)) must_== "b")
    }
    "vote like their only learner" in {
      val alone: DataSet.Hypothesis =
        Ensembles.ensembleLearner(List((ds: DataSet) => Ensembles.pluralityLearner(ds)))(branching)
      branching.examples.map(alone) must_== branching.examples.map(Ensembles.pluralityLearner(branching))
    }
    "grow a forest of one tree, which predicts the target of a single example" in {
      (Ensembles.randomForestTrees(branching, 1, new Random(6L)).size must_== 1) and
        (Ensembles.randomForest(one, 3, new Random(7L))(example("A" -> "a")) must_== "yes")
    }
    "grow trees that know the values their samples miss" in {
      // the value z is rare, so some bootstrap samples miss it
      val rare = DataSet(
        List.fill(10)(example("A" -> "x", "T" -> "no")) ++ List.fill(9)(example("A" -> "y", "T" -> "yes")) :+
          example("A" -> "z", "T" -> "yes"),
        List("A"),
        "T"
      )
      Ensembles.randomForestTrees(rare, 20, new Random(11L)).forall {
        case DecisionFork(_, branches, _) => branches.keySet == Set("x", "y", "z")
        case _                            => false
      } must beTrue
    }
    "replicate no example of weight 0, nothing when n is 0, and only the only example" in {
      (Ensembles.weightedReplicate(List("x", "y"), List(1.0, 0.0), 4, new Random(8L)) must_== List.fill(4)("x")) and
        (Ensembles.weightedReplicate(List("x", "y"), List(1.0, 1.0), 0, new Random(9L)) must beEmpty) and
        (Ensembles.weightedReplicate(List("x"), List(2.0), 3, new Random(10L)) must_== List("x", "x", "x"))
    }
  }

  "The weighted majority" should {
    val ex = example("A" -> "a")
    "follow a single hypothesis" in {
      AdaBoost.weightedMajority(List(((_: Example) => "b", 0.3)), List("a", "b"))(ex) must_== "b"
    }
    "take the first value on a tie of the votes" in {
      AdaBoost.weightedMajority(List(((_: Example) => "b", 1.0), ((_: Example) => "a", 1.0)), List("a", "b"))(ex) must_==
        "a"
    }
  }

  "Naive Bayes" should {
    val single = DataSet(List.fill(3)(example("A" -> "a", "T" -> "yes")), List("A"), "T")
    "predict the class of a single example, and the only class of the examples" in {
      (NaiveBayes.discrete(one)(example("A" -> "a")) must_== "yes") and
        (NaiveBayes.discrete(single)(example("A" -> "a")) must_== "yes")
    }
    "never choose a class of prior probability 0" in {
      val classes = List[(String, Double, String => Double)](("never", 0.0, _ => 1.0), ("always", 1.0, _ => 0.5))
      NaiveBayes.simple(classes)(Seq("x", "y")) must_== "always"
    }
    "give every class probability 0 on a value never seen, and take the first class" in {
      NaiveBayes.discrete(branching)(example("A" -> "z", "B" -> "p")) must_== branching.targetValues.head
    }
    "predict the only class of the examples with Gaussian densities" in {
      (NaiveBayes.continuous(List((Vector(1.0), "c"), (Vector(2.0), "c")))(Vector(10.0)) must_== "c") and
        (NaiveBayes.continuous(List((Vector(1.0), "c")))(Vector(3.0)) must_== "c")
    }
  }

  "The linear models" should {
    "keep the initial weights after 0 epochs" in {
      (LinearRegression.gradientDescent(List((Vector(2.0), 3.0)), 0.1, 0, Vector(0.5, 0.5)) must_== Vector(0.5, 0.5)) and
        (LinearClassifier.perceptron(List((Vector(1.0, 1.0), 0)), 0.1, 0) must_== Vector(0.0, 0.0, 0.0)) and
        (LinearClassifier.logisticRegression(List((Vector(1.0), 1)), 0.1, 0) must_== Vector(0.0, 0.0))
    }
    "fit a single example" in {
      val w = LinearRegression.gradientDescent(List((Vector(2.0), 3.0)), 0.1, 1000, Vector(0.0, 0.0))
      (LinearRegression.predict(w, Vector(2.0)) must beCloseTo(3.0, 1e-6)) and
        (LinearClassifier.threshold(LinearClassifier.perceptron(List((Vector(1.0, 1.0), 0)), 0.1, 10), Vector(1.0, 1.0)) must_==
          0) and
        (LinearClassifier.logistic(LinearClassifier.logisticRegression(List((Vector(1.0), 1)), 1.0, 100), Vector(1.0)) must
          beGreaterThan(0.5))
    }
    "classify every example of a single class with the perceptron" in {
      val positives = List((Vector(1.0, 2.0), 1), (Vector(-1.0, 0.5), 1))
      val w         = LinearClassifier.perceptron(positives, 0.1, 10)
      positives.forall { case (x, y) => LinearClassifier.threshold(w, x) == y } must beTrue
    }
  }

  "The nearest neighbors" should {
    val two = List((Vector(0.0), "a"), (Vector(2.0), "b"))
    "give the class of a single example, whatever k" in {
      NearestNeighbors(List((Vector(0.0), "a")), 3)(Vector(5.0)) must_== "a"
    }
    "give a training example its own class with k = 1" in {
      two.forall { case (x, c) => NearestNeighbors(two, 1)(x) == c } must beTrue
    }
    "take the class of the first of the examples at the same distance" in {
      (NearestNeighbors(two, 1)(Vector(1.0)) must_== "a") and (NearestNeighbors(two, 2)(Vector(1.0)) must_== "a")
    }
  }

  "The support vector machines" should {
    "separate two points at their midpoint" in {
      val svm = SupportVectorMachine.train(List((Vector(0.0), -1), (Vector(2.0), 1)), new Random(11L))
      (svm.classify(Vector(-1.0)) must_== -1) and (svm.classify(Vector(3.0)) must_== 1)
    }
    "fit a single example within the tube of width epsilon" in {
      SupportVectorRegression.train(List((Vector(1.0), 2.0))).predict(Vector(1.0)) must beCloseTo(2.0, 0.11)
    }
  }

  "The expectation-maximization algorithm" should {
    val points = Vector(Vector(1.0, 2.0), Vector(3.0, 4.0), Vector(5.0, 0.0))
    val data   = Vector(Vector(1, 0), Vector(1, 1), Vector(0, 1), Vector(1, 1))
    "fit a single Gaussian at the mean of the points" in {
      val mixture = ExpectationMaximization.gaussianMixture(points, 1, new Random(12L))
      (mixture.weights must_== Vector(1.0)) and (mixture.means.head(0) must beCloseTo(3.0, 1e-9)) and
        (mixture.means.head(1) must beCloseTo(2.0, 1e-9))
    }
    "fit a single class with the frequencies of the features" in {
      val model = ExpectationMaximization.naiveBayes(data, 1, new Random(13L))
      (model.weights must_== Vector(1.0)) and (model.probabilities.head(0) must beCloseTo(0.75, 1e-9)) and
        (model.probabilities.head(1) must beCloseTo(0.75, 1e-9))
    }
    "return the initial model with no iterations" in {
      (ExpectationMaximization.gaussianMixture(points, 2, new Random(14L), maxIterations = 0).weights must_==
        Vector(0.5, 0.5)) and
        (ExpectationMaximization.naiveBayes(data, 2, new Random(15L), maxIterations = 0).responsibilities must_==
          Vector.fill(4)(Vector(0.0, 0.0)))
    }
  }

  "Learning with knowledge" should {
    val positive  = GoalExample(Map("A" -> "a"), goal = true)
    val negative  = GoalExample(Map("A" -> "a"), goal = false)
    val noExample = List.empty[GoalExample]
    "keep the initial hypothesis of current-best learning without examples, and fail on inconsistent ones" in {
      (CurrentBestLearning(noExample, Nil, new Random(16L)) must beSome(List.empty[Conjunction])) and
        (CurrentBestLearning(List(positive, negative), Nil, new Random(17L)) must beNone)
    }
    "make current-best learning consistent with a single positive example" in {
      CurrentBestLearning(List(positive), Nil, new Random(18L)).map(Hypotheses.isConsistent(positive, _)) must beSome(true)
    }
    "leave the version space empty without examples to build its hypotheses from, and on inconsistent examples" in {
      (VersionSpaceLearning(noExample) must beEmpty) and (VersionSpaceLearning(List(positive, negative)) must beEmpty)
    }
    "keep in the version space of a single example only hypotheses consistent with it" in {
      val v = VersionSpaceLearning(List(positive))
      (v.nonEmpty must beTrue) and (v.forall(Hypotheses.isConsistent(positive, _)) must beTrue)
    }
    "find the empty determination without examples, and none for inconsistent ones" in {
      (MinimalConsistentDet(Nil, List("A"), "T") must_== Some(Set.empty[String])) and
        (MinimalConsistentDet(List(Map("A" -> "a", "T" -> "x"), Map("A" -> "a", "T" -> "y")), List("A"), "T") must beNone)
    }
    "learn no clause without positive examples, and the clause of empty body without negative ones" in {
      val x      = Variable("x")
      val target = Literal("Person", List(x))
      val kb     = FOILKnowledgeBase(List(Literal("Male", List(Constant("Tom")))))
      (kb.foil(Nil, List(Map(x -> Constant("Tom"))), target)._1 must beEmpty) and
        (kb.foil(List(Map(x -> Constant("Tom"))), Nil, target)._1 must_== List(HornClause(target, Nil)))
    }
  }
}
