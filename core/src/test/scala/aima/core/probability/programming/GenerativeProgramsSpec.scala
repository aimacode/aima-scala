package aima.core.probability.programming

import org.specs2.mutable.Specification

import scala.util.Random

/**
 * @author Donato Meoli
 */
class GenerativeProgramsSpec extends Specification {

  "Poisson" should {
    "have mean lambda" in {
      val random = new Random(7L)
      val n      = 10000
      List.fill(n)(RandomDistributions.poisson(3.0, random)).sum.toDouble / n must beCloseTo(3.0 +/- 0.1)
    }
  }

  "The citation model (OUPM)" should {
    "cite papers of the world, with texts made from their author and title" in {
      val world = CitationModel.generate(10, new Random(8L), researchersOM = (1.0, 0.5))
      (world.researchers must not(beEmpty)) and
        (world.citations.size must_== (if (world.papers.isEmpty) 0 else 10)) and
        (world.citations.forall(c => world.papers.contains(c.citedPaper)) must beTrue) and
        (world.citations.forall { c =>
          c.text.length == c.citedPaper.author.name.length + c.citedPaper.title.length + 3
        } must beTrue)
    }
  }

  "NET-VISA" should {
    "generate detections of its events and noise at the given stations" in {
      val world = NetVisa.generate(List((0.0, 0.0), (45.0, 90.0)), new Random(9L), t = 36000.0)
      (world.detections.forall(d => d.station == 0 || d.station == 1) must beTrue) and
        (world.detections.forall(_.event.forall(e => world.events.contains(e))) must beTrue) and
        (world.events.forall(e => e.depth >= 0.0 && e.depth <= 700.0 && e.time >= 0.0 && e.time <= 36000.0) must beTrue) and
        (world.detections.exists(_.event.isEmpty) must beTrue)
    }
  }

  "The radar model" should {
    "produce blips from aircraft in flight and false alarms" in {
      val world = Radar.generate(20, new Random(10L))
      (world.blips.forall(b => b.time >= 0 && b.time < 20) must beTrue) and
        (world.blips.forall(b => b.source.forall(i => world.aircraft(i).track.contains(b.time))) must beTrue) and
        (world.aircraft.forall(a => a.track.contains(a.entryTime)) must beTrue) and
        (world.blips.exists(_.source.isEmpty) must beTrue)
    }
  }

  "Generate-Image" should {
    "render the letters in the font" in {
      val image = GenerateImage.render(List('a'), 32, 128, textTop = 10, textLeft = 10)
      (image(10)(10) must_== 0.0) and (image(10)(11) must_== 1.0) and (image(12)(10) must_== 1.0) and
        (image.flatten.sum must_== 10.0)
    }
    "generate a noisy 32 x 128 image" in {
      val (letters, image) = GenerateImage(new Random(11L))
      (letters.forall(_.isLetter) must beTrue) and (image.size must_== 32) and (image.forall(_.size == 128) must beTrue)
    }
  }

  "Generate-Markov-Letters" should {
    "follow the bigrams of the words" in {
      val model   = LetterBigramModel.fromWords(List("the", "then", "hen"))
      val letters = GenerateMarkovLetters(50.0, model, new Random(12L))
      (model.initial('t') must beCloseTo(2.0 / 3.0 +/- 1e-9)) and
        (letters must not(beEmpty)) and
        (letters.forall(Set('t', 'h', 'e', 'n').contains) must beTrue) and
        (letters.zip(letters.tail).forall { case (a, b) => a != 't' || b == 'h' } must beTrue)
    }
  }
}
