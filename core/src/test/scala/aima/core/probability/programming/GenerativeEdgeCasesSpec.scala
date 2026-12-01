package aima.core.probability.programming

import org.specs2.mutable.Specification

import scala.util.Random

/** The edge cases of the generative programs: rates of 0, a single citation, a single station, a single letter, and
  * detection probabilities of 0 and 1.
  *
  * @author Donato Meoli
  */
class GenerativeEdgeCasesSpec extends Specification {

  "GENERATE-IMAGE" should {
    "draw no letters with rate 0, and render them as a blank image" in {
      (GenerateImage.generateLetters(0.0, new Random(1L)) must beEmpty) and
        (GenerateImage.render(Nil, 4, 8, 1, 1).flatten.forall(_ == 0.0) must beTrue)
    }
  }

  "GENERATE-MARKOV-LETTERS" should {
    "generate no letters with rate 0, and only the letter of a model of one-letter words" in {
      val a = LetterBigramModel.fromWords(List("a"))
      (GenerateMarkovLetters(0.0, a, new Random(2L)) must beEmpty) and
        (GenerateMarkovLetters(5.0, a, new Random(3L)).forall(_ == 'a') must beTrue)
    }
  }

  "The citation model" should {
    "generate no citations when none is asked for, and one citation of a paper of the world" in {
      val none  = CitationModel.generate(0, new Random(4L))
      val world = CitationModel.generate(1, new Random(5L))
      (none.citations must beEmpty) and
        (world.citations.size must_== (if (world.papers.isEmpty) 0 else 1)) and
        (world.citations.forall(c => world.papers.contains(c.citedPaper)) must beTrue)
    }
  }

  "NET-VISA" should {
    "generate no events and no detections without time and stations" in {
      NetVisa.generate(Nil, new Random(6L), t = 0.0) must_== SeismicWorld(Nil, Nil)
    }
    "make every detection of a single station come from it" in {
      NetVisa.generate(List((0.0, 0.0)), new Random(7L)).detections.forall(_.station == 0) must beTrue
    }
  }

  "The radar" should {
    "show no aircraft and no blips without steps" in {
      Radar.generate(0, new Random(8L)) must_== RadarWorld(Vector.empty, Nil)
    }
    "make no blips with detection probability 0 and no false alarms" in {
      Radar.generate(10, new Random(9L), falseAlarmRate = 0.0, detectionProbability = _ => 0.0).blips must beEmpty
    }
    "detect every aircraft at every step with detection probability 1, when none leaves" in {
      val steps = 10
      val world = Radar.generate(steps, new Random(10L), exitProbability = 0.0, falseAlarmRate = 0.0,
        detectionProbability = _ => 1.0)
      (world.blips.size must_== world.aircraft.map(a => steps - a.entryTime).sum) and
        (world.blips.forall(_.source.isDefined) must beTrue)
    }
  }
}
