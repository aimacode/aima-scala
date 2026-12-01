package aima.core.nlp

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class CiphersSpec extends Specification {

  "The text utilities" should {
    "split a text into lower-case words and canonicalize it" in {
      (Text.words("``EGAD!'' Edgar cried.") must beEqualTo(List("egad", "edgar", "cried"))) and
        (Text.canonicalize("``EGAD!'' Edgar cried.") must beEqualTo("egad edgar cried"))
    }
    "give the bigrams of characters" in {
      Text.bigrams("this") must beEqualTo(List("th", "hi", "is"))
    }
    "translate each character" in {
      ShiftCipher.translate("orange apple lemon ", c => if (c == ' ') "s " + c else c.toString) must beEqualTo(
        "oranges  apples  lemons  "
      )
    }
  }

  "The shift cipher" should {
    "shift the letters, keeping case and punctuation" in {
      (ShiftCipher.shiftEncode("abc z", 1) must beEqualTo("bcd a")) and
        (ShiftCipher.shiftEncode("This is a secret message.", 17) must beEqualTo("Kyzj zj r jvtivk dvjjrxv."))
    }
    "be its own inverse for rot13" in {
      (ShiftCipher.rot13("Hello, world!") must beEqualTo("Uryyb, jbeyq!")) and
        (ShiftCipher.rot13(ShiftCipher.rot13("hello")) must beEqualTo("hello"))
    }
  }

  "The shift decoder trained on section 1 of Flatland" should {
    val decoder = new ShiftDecoder(FlatlandExcerpt.text)

    "decode a message shifted by 17" in {
      decoder.decode("Kyzj zj r jvtivk dvjjrxv.") must beEqualTo("This is a secret message.")
    }
    "decode a message in rot13" in {
      decoder.decode(ShiftCipher.rot13("Hello, world!")) must beEqualTo("Hello, world!")
    }
  }

  "The permutation decoder trained on section 1 of Flatland" should {
    "decode \"aba\" as the word \"eye\"" in {
      new PermutationDecoder(Text.canonicalize(FlatlandExcerpt.text)).decode("aba") must beEqualTo("eye")
    }
  }
}
