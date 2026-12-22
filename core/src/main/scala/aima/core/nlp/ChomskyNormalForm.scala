package aima.core.nlp

import scala.collection.mutable

/**
  * The conversion of a context-free grammar into Chomsky normal form, where every rule is X &rarr; Y Z or X &rarr;
  * word and the start symbol never occurs on a right-hand side, in the five steps of exercise 23.10 (3rd edition):
  *
  *   - (a) a new start symbol S' takes the place of S everywhere, and S &rarr; S' is added;
  *   - (b) rules with an empty right-hand side are not supported (the grammars of the book have none);
  *   - (c) a word inside a longer right-hand side is replaced by a new symbol W_word, with W_word &rarr; word;
  *   - (d) each unit rule X &rarr; Y is replaced by X &rarr; rhs for every rule Y &rarr; rhs (a cycle of unit rules
  *     only adds derivations that already exist);
  *   - (e) each X &rarr; Y Z ... is split into X &rarr; Y Z' and Z' &rarr; Z ..., where the new symbol is named after
  *     the symbols it stands for and is shared by the rules with the same tail.
  *
  * The symbols the start symbol no longer reaches are dropped; the result generates the same sentences.
  *
  * @author Donato Meoli
  */
object ChomskyNormalForm {

  def apply(grammar: Grammar, start: String = "S"): Grammar = {
    val names = mutable.Set.from(grammar.rules.keys ++ grammar.lexicon.keys)
    def fresh(name: String): String = {
      val unused = Iterator.iterate(name)(_ + "'").dropWhile(names.contains).next()
      names += unused
      unused
    }

    // (a) a new start symbol, which then occurs only on the left-hand side of S -> S'
    val newStart                 = fresh(start + "'")
    def rename(s: String): String = if (s == start) newStart else s
    val renamed = grammar.rules.toList.flatMap { case (lhs, alternatives) => alternatives.map(rhs => (rename(lhs), rhs.map(rename))) }
    val rules0  = renamed :+ ((start, List(newStart)))
    val words0  = grammar.lexicon.toList.flatMap { case (category, words) => words.map(w => (rename(category), w)) }

    // (b) no empty right-hand sides
    require(rules0.forall(_._2.nonEmpty), "rules with an empty right-hand side are not supported")

    // (c) words only in rules of the form X -> word
    val categories  = rules0.map(_._1).toSet ++ words0.map(_._1)
    val wordSymbols = mutable.LinkedHashMap.empty[String, String]
    val lexicon     = mutable.ListBuffer.from(words0)
    val rules = rules0.flatMap {
      case (lhs, List(word)) if !categories(word) =>
        lexicon += ((lhs, word))
        None
      case (lhs, rhs) =>
        Some((lhs, rhs.map { s =>
          if (categories(s)) s
          else
            wordSymbols.getOrElseUpdate(s, {
              val symbol = fresh("W_" + s)
              lexicon += ((symbol, s))
              symbol
            })
        }))
    }

    // (d) no unit rules X -> Y: X takes the rules and the words of every Y it reaches
    val units = rules.collect { case (lhs, List(y)) => (lhs, y) }.groupMap(_._1)(_._2)
    def reach(x: String, chain: Set[String]): List[String] =
      units.getOrElse(x, Nil).filterNot(chain).flatMap(y => y :: reach(y, chain + y))
    val symbols = (rules.map(_._1) ++ lexicon.map(_._1)).distinct
    val merged = symbols.flatMap { x =>
      (x :: reach(x, Set(x))).distinct.flatMap(y => rules.collect { case (`y`, rhs) if rhs.size > 1 => (x, rhs) })
    }.distinct
    val words = symbols.flatMap { x =>
      (x :: reach(x, Set(x))).distinct.flatMap(y => lexicon.collect { case (`y`, w) => (x, w) })
    }.distinct

    // (e) binary right-hand sides, sharing the new symbol of a common tail
    val tails  = mutable.LinkedHashMap.empty[List[String], String]
    val binary = mutable.ListBuffer.empty[(String, List[String])]
    def tailSymbol(tail: List[String]): String = tails.getOrElse(tail, {
      val symbol = fresh(tail.mkString("_"))
      tails(tail) = symbol
      binary += ((symbol, List(tail.head, if (tail.size == 2) tail(1) else tailSymbol(tail.tail))))
      symbol
    })
    merged.foreach {
      case (lhs, rhs) => binary += ((lhs, if (rhs.size == 2) rhs else List(rhs.head, tailSymbol(rhs.tail))))
    }

    // keep only what the start symbol reaches
    val byLhs = binary.toList.distinct.groupMap(_._1)(_._2)
    def reachable(frontier: List[String], seen: Set[String]): Set[String] = frontier match {
      case Nil => seen
      case x :: rest =>
        val next = byLhs.getOrElse(x, Nil).flatten.filterNot(seen).distinct
        reachable(next ++ rest, seen ++ next)
    }
    val kept = reachable(List(start), Set(start))
    Grammar(
      grammar.name + " (CNF)",
      byLhs.filter { case (lhs, _) => kept(lhs) },
      words.filter { case (category, _) => kept(category) }.groupMap(_._1)(_._2)
    )
  }

  /** The probabilistic grammar in Chomsky normal form, by the same five steps: a rule that replaces a unit rule X
    * &rarr; Y by X &rarr; rhs has the product of their probabilities, rules and words reached in more than one way
    * add up their probabilities, and the rules W_word &rarr; word and Z&prime; &rarr; Z ... of steps (c) and (e) have
    * probability 1, so that every sentence keeps its probability. A cycle of unit rules is rejected, since it would
    * make the probabilities an infinite sum.
    */
  def probabilistic(grammar: ProbGrammar, start: String = "S"): ProbGrammar = {
    val names = mutable.Set.from(grammar.rules.keys ++ grammar.lexicon.keys)
    def fresh(name: String): String = {
      val unused = Iterator.iterate(name)(_ + "'").dropWhile(names.contains).next()
      names += unused
      unused
    }

    // (a) a new start symbol, which then occurs only on the left-hand side of S -> S'
    val newStart                  = fresh(start + "'")
    def rename(s: String): String = if (s == start) newStart else s
    val rules0 = grammar.rules.toList.flatMap {
      case (lhs, alternatives) => alternatives.map { case (rhs, p) => (rename(lhs), rhs.map(rename), p) }
    } :+ ((start, List(newStart), 1.0))
    val words0 = grammar.lexicon.toList.flatMap {
      case (category, entries) => entries.map { case (w, p) => (rename(category), w, p) }
    }

    // (b) no empty right-hand sides
    require(rules0.forall(_._2.nonEmpty), "rules with an empty right-hand side are not supported")

    // (c) words only in rules of the form X -> word
    val categories  = rules0.map(_._1).toSet ++ words0.map(_._1)
    val wordSymbols = mutable.LinkedHashMap.empty[String, String]
    val lexicon     = mutable.ListBuffer.from(words0)
    val rules = rules0.flatMap {
      case (lhs, List(word), p) if !categories(word) =>
        lexicon += ((lhs, word, p))
        None
      case (lhs, rhs, p) =>
        Some((lhs, rhs.map { s =>
          if (categories(s)) s
          else
            wordSymbols.getOrElseUpdate(s, {
              val symbol = fresh("W_" + s)
              lexicon += ((symbol, s, 1.0))
              symbol
            })
        }, p))
    }

    // (d) no unit rules X -> Y: X takes the rules and the words of every Y it reaches, with the product of the
    // probabilities of the unit rules on the way
    val units = rules.collect { case (lhs, List(y), p) => (lhs, (y, p)) }.groupMap(_._1)(_._2)
    def reach(x: String, p: Double, chain: Set[String]): List[(String, Double)] =
      units.getOrElse(x, Nil).flatMap {
        case (y, _) if chain(y) => throw new IllegalArgumentException(s"a cycle of unit rules through $y")
        case (y, q)             => (y, p * q) :: reach(y, p * q, chain + y)
      }
    val merged = mutable.LinkedHashMap.empty[(String, List[String]), Double]
    val words  = mutable.LinkedHashMap.empty[(String, String), Double]
    (rules.map(_._1) ++ lexicon.map(_._1)).distinct.foreach { x =>
      ((x, 1.0) :: reach(x, 1.0, Set(x))).foreach {
        case (y, q) =>
          rules.foreach {
            case (`y`, rhs, p) if rhs.size > 1 => merged((x, rhs)) = merged.getOrElse((x, rhs), 0.0) + q * p
            case _                             =>
          }
          lexicon.foreach {
            case (`y`, w, p) => words((x, w)) = words.getOrElse((x, w), 0.0) + q * p
            case _           =>
          }
      }
    }

    // (e) binary right-hand sides, sharing the new symbol of a common tail
    val tails  = mutable.LinkedHashMap.empty[List[String], String]
    val binary = mutable.LinkedHashMap.empty[(String, List[String]), Double]
    def add(lhs: String, rhs: List[String], p: Double): Unit =
      binary((lhs, rhs)) = binary.getOrElse((lhs, rhs), 0.0) + p
    def tailSymbol(tail: List[String]): String = tails.getOrElse(tail, {
      val symbol = fresh(tail.mkString("_"))
      tails(tail) = symbol
      add(symbol, List(tail.head, if (tail.size == 2) tail(1) else tailSymbol(tail.tail)), 1.0)
      symbol
    })
    merged.foreach {
      case ((lhs, rhs), p) => add(lhs, if (rhs.size == 2) rhs else List(rhs.head, tailSymbol(rhs.tail)), p)
    }

    // keep only what the start symbol reaches
    val byLhs = binary.toList.groupMap(_._1._1) { case ((_, rhs), p) => (rhs, p) }
    def reachable(frontier: List[String], seen: Set[String]): Set[String] = frontier match {
      case Nil => seen
      case x :: rest =>
        val next = byLhs.getOrElse(x, Nil).flatMap(_._1).filterNot(seen).distinct
        reachable(next ++ rest, seen ++ next)
    }
    val kept = reachable(List(start), Set(start))
    ProbGrammar(
      grammar.name + " (CNF)",
      byLhs.filter { case (lhs, _) => kept(lhs) },
      words.toList.collect { case ((category, w), p) if kept(category) => (category, (w, p)) }.groupMap(_._1)(_._2)
    )
  }

  /** The grammar in Chomsky normal form as a [[ProbCNFGrammar]] in which every rule has probability 1, so that the
    * table of [[CYKParse]] has a positive entry exactly for the spans the grammar derives.
    */
  def recognizer(cnf: Grammar): ProbCNFGrammar =
    ProbCNFGrammar(
      cnf.lexicon.toList.flatMap { case (category, words) => words.map(w => (category, w, 1.0)) },
      cnf.cnfRules.map { case (x, y, z) => (x, y, z, 1.0) }
    )
}
