package aima.core.probability.temporal

import org.specs2.mutable.Specification

import scala.util.Random

/**
  * @author Donato Meoli
  */
class MazeLocalizationSpec extends Specification {

  private val maze = MazeLocalization(Vector("#####", "#..##", "#...#", "#####"))

  private val policies = List(RandomWalk, SouthEastBias(0.9), BumpAndTurn)

  "the maze localization HMM" should {
    "have stochastic transition and sensor models for every policy" in {
      policies.forall { policy =>
        val hmm = maze.hmm(0.1, policy)
        hmm.transition.forall(row => math.abs(row.sum - 1) < 1e-12) &&
        hmm.prior.indices.forall(i => math.abs(hmm.sensor.values.map(_(i)).sum - 1) < 1e-12) &&
        hmm.numberOfStates == maze.states(policy).size
      } must beTrue
    }
    "move only between neighbouring free squares" in {
      val states = maze.states(RandomWalk)
      val hmm    = maze.hmm(0.1, RandomWalk)
      maze.cells must_== Vector((1, 1), (1, 2), (2, 1), (2, 2), (2, 3))
      hmm.transition(states.indexOf(MazeState((1, 1), None))).zip(states).collect { case (p, s) if p > 0 => s.cell } must_==
        Vector((1, 2), (2, 1))
    }
    "push a southeast-biased robot to the south and the east" in {
      val states = maze.states(SouthEastBias(1.0))
      val row    = maze.hmm(0.1, SouthEastBias(1.0)).transition(states.indexOf(MazeState((2, 2), None)))
      // from (2, 2) the free headings are north, west and east: all the mass goes east
      row(states.indexOf(MazeState((2, 3), None))) must beCloseTo(1.0, 1e-12)
    }
    "keep the heading of a bump-and-turn robot until it meets a wall" in {
      val states = maze.states(BumpAndTurn)
      val hmm    = maze.hmm(0.1, BumpAndTurn)
      def next(s: MazeState) = hmm.transition(states.indexOf(s)).zip(states).collect { case (p, t) if p > 0 => (t, p) }
      next(MazeState((2, 1), Some('E'))) must_== Vector((MazeState((2, 2), Some('E')), 1.0))
      next(MazeState((2, 3), Some('E'))).map(_._1) must_== Vector(MazeState((2, 2), Some('W')))
    }
    "sense the walls without error when epsilon is 0" in {
      val states = maze.states(RandomWalk)
      maze.hmm(0.0, RandomWalk).sensor(List(true, false, true, false))(states.indexOf(MazeState((1, 1), None))) must_== 1.0
    }
  }

  "sampling a hidden Markov model" should {
    "follow the transitions and the sensor model" in {
      val hmm               = maze.hmm(0.0, RandomWalk)
      val (states, evidence) = hmm.sample(50, new Random(3L))
      states.size must_== 50
      states.zip(states.tail).forall { case (i, j) => hmm.transition(i)(j) > 0 } must beTrue
      states.zip(evidence).forall { case (i, e) => hmm.sensor(e)(i) == 1.0 } must beTrue
    }
    "start from the given distribution" in {
      val hmm = maze.hmm(0.0, BumpAndTurn)
      val start = maze.states(BumpAndTurn).map(s => if (s == MazeState((2, 1), Some('E'))) 1.0 else 0.0)
      hmm.sample(2, new Random(5L), start)._1.map(maze.states(BumpAndTurn)) must_==
        List(MazeState((2, 2), Some('E')), MazeState((2, 3), Some('E')))
    }
  }

  "the mixture of hidden Markov models" should {
    "be block diagonal, and its filtered blocks sum to the posterior of each model" in {
      val models = List(HiddenMarkovModel.umbrella, HiddenMarkovModel.umbrella.copy(sensor = Map(true -> Vector(0.5, 0.5), false -> Vector(0.5, 0.5))))
      val mix    = HiddenMarkovModel.mixture(models, List(0.5, 0.5))
      HiddenMarkovModel.components(models) must_== Vector(0, 0, 1, 1)
      mix.transition(0) must_== Vector(0.7, 0.3, 0.0, 0.0)
      mix.transition(3) must_== Vector(0.0, 0.0, 0.3, 0.7)
      val evidence = List(true, true, true)
      val f        = evidence.foldLeft(mix.prior)(mix.forward)
      // the posterior of the first model is P(e | model 1) / (P(e | model 1) + P(e | model 2)), by the forward algorithm
      def likelihood(m: HiddenMarkovModel[Boolean]) =
        evidence.foldLeft(m.prior) { (g, e) => Matrix.pointwise(m.sensor(e), Matrix.times(m.transition.transpose, g)) }.sum
      val expected = likelihood(models(0)) / (likelihood(models(0)) + likelihood(models(1)))
      (f(0) + f(1)) must beCloseTo(expected, 1e-12)
    }
  }
}
