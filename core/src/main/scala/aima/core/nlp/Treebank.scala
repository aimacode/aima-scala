package aima.core.nlp

import scala.annotation.tailrec

/** Trees in the bracketed notation of the Penn Treebank, such as the annotated tree of figure 23.8 (23.6 in the
  * 3rd edition), and the traces that mark the movement of a phrase.
  *
  * In the notation, a phrase is written (LABEL constituent ...), where a constituent is a word or another phrase.
  * A label may end with an index, as NP-2, and a trace *-2 is an empty constituent that stands for the phrase with
  * that index, moved elsewhere in the tree. Labels with a function tag, such as SBAR-ADV, have no index.
  *
  * @author Donato Meoli
  */
object Treebank {

  /** Reads a tree, or returns None if the text is not a single well-formed tree. */
  def parse(text: String): Option[Tree] = {
    val tokens = text.replace("(", " ( ").replace(")", " ) ").split("\\s+").filter(_.nonEmpty).toList

    // the phrase starting after its "(", and the tokens after its ")"
    def phrase(rest: List[String]): Option[(Tree, List[String])] = rest match {
      case label :: more if label != "(" && label != ")" =>
        constituents(more, Nil).map { case (children, after) => (Phrase(label, children), after) }
      case _ => None
    }

    @tailrec def constituents(rest: List[String], acc: List[Tree]): Option[(List[Tree], List[String])] = rest match {
      case ")" :: after => Some((acc.reverse, after))
      case "(" :: more =>
        phrase(more) match {
          case Some((child, after)) => constituents(after, child :: acc)
          case None                 => None
        }
      case word :: after => constituents(after, Word(word) :: acc)
      case Nil           => None
    }

    tokens match {
      case "(" :: rest =>
        phrase(rest).collect { case (tree, Nil) => tree }
      case _ => None
    }
  }

  def isTrace(word: String): Boolean = word.startsWith("*")

  /** The words of the sentence, from left to right, without the traces. */
  def sentence(tree: Tree): List[String] = tree.words.filterNot(isTrace)

  /** The index of a label such as NP-2, if it has one. */
  def labelIndex(label: String): Option[Int] = label.lastIndexOf('-') match {
    case -1 => None
    case i =>
      val suffix = label.substring(i + 1)
      if (i > 0 && suffix.nonEmpty && suffix.forall(_.isDigit)) Some(suffix.toInt) else None
  }

  /** Maps the index of each trace *-n in the tree to the words of the phrase labeled with index n. */
  def traces(tree: Tree): Map[Int, List[String]] = {
    def all(t: Tree): List[Tree] = t match {
      case Word(_)                 => List(t)
      case Phrase(_, constituents) => t :: constituents.flatMap(all)
    }

    val subtrees = all(tree)
    val indexed = subtrees.collect {
      case p @ Phrase(label, _) if labelIndex(label).isDefined => labelIndex(label).get -> sentence(p)
    }.toMap
    val traced = subtrees.collect {
      case Word(w) if w.startsWith("*-") && labelIndex(w).isDefined => labelIndex(w).get
    }
    traced.distinct.flatMap(n => indexed.get(n).map(n -> _)).toMap
  }

  /** The annotated tree from the Penn Treebank for the sentence "Her eyes were glazed as if she didn't hear or even
    * see him.", as in figure 23.8 (3rd edition: 23.6, whose labels add the function tag SBJ to the subjects).
    */
  val sentenceTree: Tree = parse(
    """(S (NP-2 Her eyes)
      |   (VP were
      |       (VP glazed
      |           (NP *-2)
      |           (SBAR-ADV as if
      |               (S (NP she)
      |                  (VP did n't
      |                      (VP (VP hear (NP *-1))
      |                          or
      |                          (VP (ADVP even) see (NP *-1))
      |                          (NP-1 him)))))))
      |   .)""".stripMargin
  ).getOrElse(Phrase("S", Nil))
}
