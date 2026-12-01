package aima.core.util

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class PowersOf2Spec extends Specification {

  "POWERS-OF-2 must yield 1, 2, 4, 8, 16, 32 to begin with" in {
    PowersOf2().take(6).toList must beEqualTo(List(1, 2, 4, 8, 16, 32).map(BigInt(_)))
  }

  "POWERS-OF-2 must go on beyond the range of a Long" in {
    PowersOf2()(64) must beEqualTo(BigInt(2).pow(64))
  }


  "POWERS-OF-2 must start from 2 to the power 0" in {
    PowersOf2().head must beEqualTo(BigInt(1))
  }
}
