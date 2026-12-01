package aima.core.exercises

import aima.core.nlp.{CYKParse, ChartParse, Grammar, Phrase, ProbCNFGrammar, Tree, Word}
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering

/**
 * Tests of the exercises of chapter 23 (Natural Language for Communication) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises23Spec extends Specification {

  /** The number of derivations of the words from i (included) to j (excluded) as the category, by dynamic programming. */
  def derivations(grammar: Grammar, words: Vector[String], category: String, i: Int, j: Int): Long = {
    val lexical = if (j == i + 1 && grammar.isa(words(i), category)) 1L else 0L
    lexical + grammar.rewritesFor(category).map(rhs => sequences(grammar, words, rhs, i, j)).sum
  }

  def sequences(grammar: Grammar, words: Vector[String], rhs: List[String], i: Int, j: Int): Long = rhs match {
    case Nil         => if (i == j) 1L else 0L
    case List(last)  => if (j > i) derivations(grammar, words, last, i, j) else 0L
    case first :: rest =>
      (i + 1 until j).map { k =>
        val left = derivations(grammar, words, first, i, k)
        if (left == 0L) 0L else left * sequences(grammar, words, rest, k, j)
      }.sum
  }

  // 23-Natural-Language-For-Communication/ex_7
  "ch23_ex7: grammars B and C generate 'someone walked slowly to the supermarket', A does not" in {
    val lexicon = Grammar.lexiconOf(
      "Pronoun" -> "someone",
      "Verb"    -> "walked",
      "Adv"     -> "slowly",
      "Prep"    -> "to",
      "Article" -> "the",
      "Noun"    -> "supermarket"
    )
    val a = Grammar(
      "A",
      Grammar.rulesOf(
        "S"  -> "NP VP",
        "NP" -> "Pronoun | Article Noun | Noun",
        "VP" -> "VP PP | VP Adv Adv | Verb",
        "PP" -> "Prep NP"
      ),
      lexicon
    )
    val b = Grammar(
      "B",
      Grammar.rulesOf(
        "S"    -> "NP VP",
        "NP"   -> "Pronoun | Noun | Article NP",
        "VP"   -> "Verb Vmod",
        "Vmod" -> "Adv Vmod | Adv",
        "Adv"  -> "PP",
        "PP"   -> "Prep NP"
      ),
      lexicon
    )
    val c = Grammar(
      "C",
      Grammar.rulesOf(
        "S"   -> "NP VP",
        "NP"  -> "Pronoun | Article NP | Noun",
        "VP"  -> "Verb Adv",
        "Adv" -> "Adv Adv | PP",
        "PP"  -> "Prep NP"
      ),
      lexicon
    )
    val sentence = Grammar.tokenize("someone walked slowly to the supermarket")
    val parses   = List(a, b, c).map(g => ChartParse.parses(g, sentence))
    parses.map(_.nonEmpty) must beEqualTo(List(false, true, true))
    parses.flatten.forall(_.tree.words == sentence) must beTrue
  }

  // 23-Natural-Language-For-Communication/ex_11
  "ch23_ex11: the chart parses of 'Sally swims in streams and pools' are all the derivations of the grammar" in {
    val grammar = Grammar(
      "toy",
      Grammar.rulesOf(
        "S"  -> "NP VP",
        "NP" -> "Noun | NP Conj NP | NP PP",
        "VP" -> "Verb | VP Conj VP | VP PP",
        "PP" -> "Prep NP"
      ),
      Grammar.lexiconOf(
        "Noun" -> "Sally | pools | streams | swims",
        "Prep" -> "in",
        "Verb" -> "pools | streams | swims",
        "Conj" -> "and"
      )
    )
    val sentence = Grammar.tokenize("Sally swims in streams and pools")
    val parses   = ChartParse.parses(grammar, sentence)
    parses.forall(_.tree.words == sentence) must beTrue
    parses.map(_.tree).distinct.size.toLong must beEqualTo(derivations(grammar, sentence.toVector, "S", 0, sentence.size))
    parses.size must beGreaterThan(1)
  }

  // 23-Natural-Language-For-Communication/ex_13
  "ch23_ex13: CYK on 'I can fish' returns the more probable of its two parses" in {
    // the PCFG in Chomsky normal form: the unit rules NP -> Noun and NP -> Pronoun folded into the lexicon
    val grammar = ProbCNFGrammar(
      List(
        ("NP", "I", 0.4 * 0.4),
        ("NP", "can", 0.6 * 0.1),
        ("NP", "fish", 0.6 * 0.3),
        ("Verb", "can", 0.01),
        ("Verb", "fish", 0.1),
        ("Modal", "can", 0.3)
      ),
      List(("S", "NP", "VP", 1.0), ("VP", "Verb", "NP", 0.8), ("VP", "Modal", "Verb", 0.2))
    )
    val modalVerb = 1.0 * (0.4 * 0.4) * 0.2 * 0.3 * 0.1
    val verbNoun  = 1.0 * (0.4 * 0.4) * 0.8 * 0.01 * (0.6 * 0.3)
    val parse     = CYKParse.parse(Grammar.tokenize("I can fish"), grammar)
    parse.map(_._2) must beSome(beCloseTo(math.max(modalVerb, verbNoun), 1e-15))
    parse.map(_._1.words) must beSome(List("I", "can", "fish"))
    modalVerb must beGreaterThan(verbNoun)
  }

  import Exercises23Partial._

  // 23-Natural-Language-For-Communication/ex_3
  "ch23_ex3: which phrases the VP grammar generates, and the probability of 'is well well'" in {
    val (g, p) = pcfg(List("0.1: VP -> Verb", "0.2: VP -> Copula Adjective", "0.5: VP -> Verb The Noun", "0.2: VP -> VP Adverb",
      "1: The -> the", "0.5: Verb -> is", "0.5: Verb -> shoots", "0.8: Copula -> is", "0.2: Copula -> seems",
      "0.5: Adjective -> unwell", "0.5: Adjective -> well", "0.5: Adverb -> well", "0.5: Adverb -> badly",
      "0.6: Noun -> duck", "0.4: Noun -> well"))
    def vp(s: String) = ChartParse.parses(g, Grammar.tokenize(s), "VP").map(_.tree).distinct
    List("shoots the duck well well well", "seems the well well", "shoots the unwell well badly").map(s => vp(s).nonEmpty) must
      beEqualTo(List(true, false, false))
    val parses = vp("is well well")
    parses.forall(_.words == List("is", "well", "well")) must beTrue
    parses.size must beEqualTo(2)
    parses.map(treeProbability(_, p)).sum must beCloseTo(0.2 * 0.2 * 0.1 * 0.5 * 0.5 * 0.5 + 0.2 * 0.2 * 0.8 * 0.5 * 0.5, 1e-12)
  }

  // 23-Natural-Language-For-Communication/ex_4
  "ch23_ex4: which phrases the NP grammar with an empty AdjString generates, and the probability of 'the green green'" in {
    val (g, p) = pcfg(List("0.6: NP -> Det AdjString Noun", "0.4: NP -> Det NounNounCompound", "0.5: AdjString -> Adj AdjString",
      "0.5: AdjString -> ", "1: NounNounCompound -> Noun Noun", "0.8: Det -> the", "0.2: Det -> a", "0.5: Adj -> small",
      "0.5: Adj -> green", "0.6: Noun -> village", "0.4: Noun -> green"))
    def np(s: String) = ChartParse.parses(g, Grammar.tokenize(s), "NP").map(_.tree).distinct
    List("a small green village", "a green green green", "a small village green").map(s => np(s).nonEmpty) must
      beEqualTo(List(true, true, false))
    val parses = np("the green green")
    parses.forall(_.words == List("the", "green", "green")) must beTrue
    parses.size must beEqualTo(2)
    parses.map(treeProbability(_, p)).sum must beCloseTo(0.6 * 0.8 * (0.5 * 0.5 * 0.5) * 0.4 + 0.4 * 0.8 * 1 * 0.4 * 0.4, 1e-12)
  }

  // 23-Natural-Language-For-Communication/ex_6
  "ch23_ex6: grammars of a^n b^n and of the palindromes of even length" in {
    val lexicon = Grammar.lexiconOf("A" -> "a", "B" -> "b")
    val anbn    = Grammar("anbn", Grammar.rulesOf("S" -> "A S B | A B"), lexicon)
    val pal     = Grammar("pal", Grammar.rulesOf("S" -> "A S A | B S B | A A | B B"), lexicon)
    val strings = (1 to 6).toList.flatMap(n => List.fill(n)(List("a", "b")).foldLeft(List(List.empty[String]))((acc, l) => for { s <- acc; c <- l } yield s :+ c))
    strings.forall { s =>
      val n      = s.size / 2
      val isAnbn = s.size % 2 == 0 && s.indices.forall(i => s(i) == (if (i < n) "a" else "b"))
      val isPal  = s.size % 2 == 0 && s == s.reverse
      ChartParse.parses(anbn, s).nonEmpty == isAnbn && ChartParse.parses(pal, s).nonEmpty == isPal
    } must beTrue
  }

  // 23-Natural-Language-For-Communication/ex_12
  "ch23_ex12: subject-verb agreement accepts 'I smell the wumpus' and rejects 'I smells the wumpus'" in {
    val g = Grammar(
      "agree",
      Grammar.rulesOf("S" -> "NP1 VP1 | NP3 VP3", "VP1" -> "Verb1 NP1 | Verb1 NP3", "VP3" -> "Verb3 NP1 | Verb3 NP3",
        "NP3" -> "Article Noun"),
      Grammar.lexiconOf("NP1" -> "I", "Verb1" -> "smell", "Verb3" -> "smells", "Article" -> "the", "Noun" -> "wumpus")
    )
    ChartParse.parses(g, Grammar.tokenize("I smell the wumpus")).size must beEqualTo(1)
    ChartParse.parses(g, Grammar.tokenize("I smells the wumpus")).size must beEqualTo(0)
    ChartParse.parses(g, Grammar.tokenize("the wumpus smells I")).size must beEqualTo(1)
  }

  // 23-Natural-Language-For-Communication/ex_15
  "ch23_ex15: article-noun agreement: 'agents' and 'an agent' are noun phrases, 'agent' and 'an agents' are not" in {
    val g = Grammar(
      "E1",
      Grammar.rulesOf("NP" -> "NounPl | ArticleSg NounSg | ArticleAny NounSg | ArticleAny NounPl"),
      Grammar.lexiconOf("NounSg" -> "agent", "NounPl" -> "agents", "ArticleSg" -> "a | an", "ArticleAny" -> "the")
    )
    List("agents", "an agent", "agent", "an agents", "the agent", "the agents")
      .map(s => ChartParse.parses(g, Grammar.tokenize(s), "NP").nonEmpty) must
      beEqualTo(List(true, true, false, false, true, true))
  }

  // 23-Natural-Language-For-Communication/ex_14
  "ch23_ex14: the augmented grammar of a^n b^n c^n accepts exactly those strings" in {
    import Exercises23Parity.accepts
    val strings = (1 to 6).toList.flatMap { n =>
      List.fill(n)(List("a", "b", "c")).foldLeft(List(List.empty[String]))((acc, l) => for { s <- acc; c <- l } yield s :+ c)
    }
    strings.forall { s =>
      val k = s.size / 3
      accepts(s) == (s.size % 3 == 0 && s == List.fill(k)("a") ++ List.fill(k)("b") ++ List.fill(k)("c"))
    } must beTrue
    (3 to 5).forall { k =>
      val (as, bs, cs) = (List.fill(k)("a"), List.fill(k)("b"), List.fill(k)("c"))
      accepts(as ++ bs ++ cs) && !accepts(("a" :: as) ++ bs.tail ++ cs) && !accepts(as ++ cs ++ bs) &&
      !accepts(as.tail ++ bs ++ ("c" :: cs))
    } must beTrue
  }

  // 23-Natural-Language-For-Communication/ex_2
  "ch23_ex2: an HMM as a PCFG: the inside probability of a sentence is the forward probability of the HMM" in {
    val prior = Map("A" -> 0.6, "B" -> 0.4)
    val a     = Map("A" -> Map("A" -> 0.7, "B" -> 0.3), "B" -> Map("A" -> 0.2, "B" -> 0.8))
    val o     = Map("A" -> Map("x" -> 0.9, "y" -> 0.1), "B" -> Map("x" -> 0.3, "y" -> 0.7))
    val states = List("A", "B")
    // S -> N_s with the prior; N_s -> w N_t emits w and moves to t; N_s -> w emits the last word
    val rules: Map[String, List[(List[String], Double)]] =
      Map("S" -> states.map(s => (List("N_" + s), prior(s)))) ++ states.map { s =>
        ("N_" + s) -> ((for { w <- List("x", "y"); t <- states } yield (List(w, "N_" + t), o(s)(w) * a(s)(t))) ++
          List("x", "y").map(w => (List(w), o(s)(w))))
      }
    (1 to 4).forall { length =>
      List.fill(length)(List("x", "y")).foldLeft(List(List.empty[String]))((acc, ws) => for { s <- acc; w <- ws } yield s :+ w)
        .forall { sentence =>
          val forward = sentence.tail.foldLeft(states.map(s => prior(s) * o(s)(sentence.head))) { (f, w) =>
            states.map(t => states.indices.map(i => f(i) * a(states(i))(t)).sum * o(t)(w))
          }
          math.abs(Exercises23Inside.inside(rules, "S", sentence) - forward.sum) < 1e-12
        }
    } must beTrue
  }

  // 23-Natural-Language-For-Communication/ex_20
  "ch23_ex20: a bigram model puts most scrambled phrases of four words back in order" in {
    val text            = aima.core.nlp.Text.words(aima.data.AimaTestData.zola)
    val (train, test)   = text.splitAt(100000)
    val bigrams         = train.zip(train.drop(1)).groupMapReduce(identity)(_ => 1)(_ + _)
    val unigrams        = train.groupMapReduce(identity)(_ => 1)(_ + _)
    val vocabulary      = unigrams.size + 1
    def logp(sequence: List[String]): Double =
      sequence.zip(sequence.drop(1)).map {
        case pair @ (first, _) => math.log((bigrams.getOrElse(pair, 0) + 1.0) / (unigrams.getOrElse(first, 0) + vocabulary))
      }.sum
    val random    = new scala.util.Random(2320L)
    val testWords = test.toVector
    val recovered = List.fill(300)(random.nextInt(testWords.size - 4)).count { s =>
      val phrase = testWords.slice(s, s + 4).toList
      phrase.permutations.maxBy(logp) == phrase
    }
    // four times the 1 in 24 of a random order
    recovered must beGreaterThanOrEqualTo(50)
  }
}

/** Probabilistic grammars written as lines "p: X -> Y Z" (lowercase words are terminals) for the chart parser. */
object Exercises23Partial {

  def pcfg(lines: List[String]): (Grammar, Map[String, Double]) = {
    val parsed = lines.map { line =>
      val Array(p, rule) = line.split(": ", 2)
      val Array(lhs, rhs) = rule.split(" -> ", -1) match {
        case Array(l)    => Array(l, "")
        case Array(l, r) => Array(l, r)
        case other       => other.take(2)
      }
      (p.toDouble, lhs.trim, Grammar.tokenize(rhs))
    }
    val lexical = parsed.filter { case (_, _, syms) => syms.size == 1 && syms.head.head.isLower }
    val rules   = parsed.filterNot(lexical.contains)
    val grammar = Grammar(
      "g",
      rules.groupMap(_._2)(_._3),
      lexical.groupMap(_._2)(_._3.head)
    )
    (grammar, parsed.map { case (p, lhs, syms) => s"$lhs -> ${syms.mkString(" ")}" -> p }.toMap)
  }

  /** The product of the probabilities of the rules of the tree. */
  def treeProbability(tree: Tree, p: Map[String, Double]): Double = tree match {
    case Phrase(label, List(Word(w))) if p.contains(s"$label -> $w") => p(s"$label -> $w")
    case Phrase(label, children) =>
      val labels = children.collect {
        case Phrase(l, _) => l
        case Word(w)      => w
      }
      p(s"$label -> ${labels.mkString(" ")}") * children.collect { case ph: Phrase => treeProbability(ph, p) }.product
    case Word(_) => 1.0
  }
}

/** The augmented grammar S -> As(n) Bs(n) Cs(n), Xs(1) -> X, Xs(n + 1) -> X Xs(n), for X = A, B, C. */
object Exercises23Parity {

  /** The derivations of Xs(n) from position i of the words: each n with the position where it ends. */
  def derivations(letter: String, words: List[String], i: Int): List[(Int, Int)] =
    if (i < words.size && words(i) == letter)
      (1, i + 1) :: derivations(letter, words, i + 1).map { case (n, end) => (n + 1, end) }
    else Nil

  /** Whether S derives the words, the three arguments agreeing on n. */
  def accepts(words: List[String]): Boolean =
    derivations("a", words, 0).exists {
      case (n, i) =>
        derivations("b", words, i).exists {
          case (m, j) => m == n && derivations("c", words, j).exists { case (o, k) => o == n && k == words.size }
        }
    }
}

/** The inside probability of a PCFG, for exercise 23.2. */
object Exercises23Inside {

  /** The probability that start generates the words, for a PCFG given as lhs -> (rhs, p); the symbols without rules
    * are words; no right side is empty.
    */
  def inside(rules: Map[String, List[(List[String], Double)]], start: String, sentence: List[String]): Double = {
    val words = sentence.toVector
    val memo  = scala.collection.mutable.Map.empty[(List[String], Int, Int), Double]
    def symbol(x: String, i: Int, j: Int): Double =
      rules.get(x) match {
        case None       => if (j == i + 1 && words(i) == x) 1.0 else 0.0
        case Some(alts) => alts.map { case (rhs, p) => p * sequence(rhs, i, j) }.sum
      }
    def sequence(rhs: List[String], i: Int, j: Int): Double =
      memo.get((rhs, i, j)) match {
        case Some(v) => v
        case None =>
          val v = rhs match {
            case Nil       => if (i == j) 1.0 else 0.0
            case List(x)   => symbol(x, i, j)
            case x :: rest => (i + 1 until j).map(k => symbol(x, i, k) * sequence(rest, k, j)).sum
          }
          memo((rhs, i, j)) = v
          v
      }
    symbol(start, 0, words.size)
  }
}
