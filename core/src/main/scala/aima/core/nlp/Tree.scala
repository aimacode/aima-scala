package aima.core.nlp

/** A parse tree: a phrase has a category label (a nonterminal, or a lexical category above a word) and the
  * subtrees of its constituents, and a word is a leaf.
  *
  * @author Donato Meoli
  */
sealed trait Tree {

  /** The words at the leaves, from left to right. */
  def words: List[String] = this match {
    case Word(word)            => List(word)
    case Phrase(_, constituents) => constituents.flatMap(_.words)
  }
}

final case class Word(word: String) extends Tree

final case class Phrase(label: String, constituents: List[Tree]) extends Tree
