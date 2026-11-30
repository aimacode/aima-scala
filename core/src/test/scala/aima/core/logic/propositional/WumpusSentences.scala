package aima.core.logic.propositional

/**
  * The knowledge base of section 7.4.3 for the wumpus world, after the agent has visited [1,1] and [2,1].
  *
  * @author Donato Meoli
  */
object WumpusSentences {
  val P11: Symbol = Symbol("P1,1")
  val P12: Symbol = Symbol("P1,2")
  val P21: Symbol = Symbol("P2,1")
  val P22: Symbol = Symbol("P2,2")
  val P31: Symbol = Symbol("P3,1")
  val B11: Symbol = Symbol("B1,1")
  val B21: Symbol = Symbol("B2,1")

  val R1: Sentence = Not(P11)
  val R2: Sentence = Iff(B11, Or(P12, P21))
  val R3: Sentence = Iff(B21, Or(P11, Or(P22, P31)))
  val R4: Sentence = Not(B11)
  val R5: Sentence = B21

  val kb: Sentence = Sentence.conjunction(List(R1, R2, R3, R4, R5))
}
