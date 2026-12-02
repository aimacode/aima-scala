package aima.core.exercises

import aima.core.nlp.{CYKParse, ChartParse, ChomskyNormalForm, Grammar, Phrase, ProbCNFGrammar, Tree, Word}
import aima.core.probability.temporal.{HiddenMarkovModel, Viterbi}
import org.specs2.mutable.Specification

import scala.math.Ordering.Double.TotalOrdering
import scala.util.Random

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
    // as in the community answer: one parse tree in B and in C, and the six example sentences of each grammar (three
    // English, three not) with the extended lexicon
    parses.map(_.map(_.tree).distinct.size) must beEqualTo(List(0, 1, 1))
    val extended = Grammar.lexiconOf(
      "Pronoun" -> "someone | she", "Verb" -> "walked | slept | ran", "Adv" -> "slowly | soundly | very | quickly | quietly",
      "Prep" -> "to | in | after", "Article" -> "the | a", "Noun" -> "supermarket | dog | dogs | park | station | cat | dinner | garden"
    )
    val examples = Map(
      a -> List("the dog slept in the park", "she ran very quickly to the station", "the cat slept very soundly after dinner",
        "dog slept in park after the dinner", "she slept soundly very in the park", "a dogs slept in the garden"),
      b -> List("the dog ran quickly after the cat", "she slept soundly in the garden", "a cat walked in the park after dinner",
        "the the dog slept in the park", "dog ran quickly to the station", "she slept quickly soundly slowly in the park"),
      c -> List("a cat slept quietly in the garden", "someone walked to the station after dinner", "she ran to the park very quickly",
        "a the dog slept in the park", "she ran to the station quickly quickly", "a dogs ran quickly to the station")
    )
    examples.forall {
      case (g, sentences) =>
        sentences.forall(st => Grammar.tokenize(st).size >= 6 && ChartParse.parses(g.copy(lexicon = extended), Grammar.tokenize(st)).nonEmpty)
    } must beTrue
    ChartParse.parses(b.copy(lexicon = extended), Grammar.tokenize("she slept")) must beEmpty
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
    // as in the community answer: two trees, and 22 entries of CYK on the Chomsky normal form of the grammar
    parses.map(_.tree).distinct.size must beEqualTo(2)
    val table   = CYKParse(sentence, ChomskyNormalForm.recognizer(ChomskyNormalForm(grammar)))
    val entries = table.toList.collect { case ((x, start, length), (_, p)) if p > 0 => ((start - 1, length), x) }.groupMap(_._1)(_._2)
      .map { case (k, v) => k -> v.toSet }
    def at(start: Int, length: Int): Set[String] = entries.getOrElse((start, length), Set.empty)
    // 22 entries, as in the answer, and the same categories of the grammar on the cells of two words or more; the normal
    // form of the library takes the single words by new symbols, so that the cells of one word but the first have no
    // category of the grammar
    entries.values.map(_.size).sum must beEqualTo(22)
    val longer = List((0, 2) -> Set("S"), (0, 4) -> Set("S"), (0, 6) -> Set("S"), (2, 2) -> Set("PP"), (2, 4) -> Set("PP"),
      (1, 3) -> Set("NP", "VP"), (3, 3) -> Set("NP", "VP"), (1, 5) -> Set("NP", "VP"), (0, 3) -> Set.empty[String],
      (0, 5) -> Set.empty[String], (1, 2) -> Set.empty[String], (1, 4) -> Set.empty[String], (2, 3) -> Set.empty[String],
      (3, 2) -> Set.empty[String])
    longer.map { case ((st, l), _) => (st, l) -> at(st, l) } must beEqualTo(longer)
    at(4, 2).size must beEqualTo(2)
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
    // as in the community answer: the two priors, their sum, and the posteriors
    modalVerb must beCloseTo(0.00096, 1e-15)
    verbNoun must beCloseTo(0.0002304, 1e-15)
    modalVerb + verbNoun must beCloseTo(0.0011904, 1e-15)
    (math.round(modalVerb / (modalVerb + verbNoun) * 1000), math.round(verbNoun / (modalVerb + verbNoun) * 1000)) must
      beEqualTo((806L, 194L))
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
    // as in the community answer
    vp("shoots the duck well well well").map(treeProbability(_, p)).sum must beCloseTo(1.5e-4, 1e-15)
    parses.map(treeProbability(_, p)).sum must beCloseTo(0.0085, 1e-15)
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
    // as in the community answer
    np("a small green village").map(treeProbability(_, p)).sum must beCloseTo(0.00225, 1e-15)
    np("a green green green").map(treeProbability(_, p)).sum must beCloseTo(0.0015, 1e-15)
    parses.map(treeProbability(_, p)).sorted.zip(List(0.024, 0.0512)).forall { case (x, y) => math.abs(x - y) < 1e-15 } must beTrue
    parses.map(treeProbability(_, p)).sum must beCloseTo(0.0752, 1e-15)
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
    // as in the community answer: the noncontracting grammar for ww, with shadows A, B, end markers AE, BE and hatted
    // letters ah, bh, generates exactly the 30 strings ww up to length 8
    val rules: List[(List[String], List[String])] = List(
      List("S") -> List("a", "A", "S"), List("S") -> List("b", "B", "S"), List("S") -> List("a", "AE"), List("S") -> List("b", "BE"),
      List("AE") -> List("ah"), List("BE") -> List("bh"), List("ah") -> List("a"), List("bh") -> List("b")
    ) ++ (for { x <- List("A", "B"); y <- List("a", "b"); r <- List(List(x, y) -> List(y, x), List(x, y + "h") -> List(x.toLowerCase + "h", y)) } yield r)
    rules.forall { case (lhs, rhs) => rhs.size >= lhs.size } must beTrue
    @scala.annotation.tailrec
    def derive(frontier: List[List[String]], seen: Set[List[String]], generated: Set[String]): Set[String] = frontier match {
      case Nil => generated
      case form :: rest if form.forall(x => x == "a" || x == "b") => derive(rest, seen, generated + form.mkString)
      case form :: rest =>
        val next = (for {
          (lhs, rhs) <- rules
          i          <- 0 to form.size - lhs.size
          if form.slice(i, i + lhs.size) == lhs
          produced   = form.take(i) ++ rhs ++ form.drop(i + lhs.size)
          if produced.size <= 8 && !seen.contains(produced)
        } yield produced).distinct
        derive(next ++ rest, seen ++ next, generated)
    }
    val ww = derive(List(List("S")), Set(List("S")), Set.empty)
    val halves = (1 to 4).toList.flatMap(n => List.fill(n)(List("a", "b")).foldLeft(List(""))((acc, l) => for { st <- acc; ch <- l } yield st + ch))
    ww must beEqualTo(halves.map(w => w + w).toSet)
    ww.size must beEqualTo(30)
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
    // as in the community answer, with the pronouns of its grammar
    val pronouns = Grammar(
      "agreement",
      Grammar.rulesOf("S" -> "NPplain VPplain | NP3 VP3", "NPplain" -> "PronounPlain", "NP3" -> "PronounThird | Article Noun",
        "VPplain" -> "VerbPlain NP | VerbPlain", "VP3" -> "VerbThird NP | VerbThird", "NP" -> "PronounObject | Article Noun"),
      Grammar.lexiconOf("PronounPlain" -> "I | you | we | they", "PronounThird" -> "he | she | it",
        "PronounObject" -> "me | you | him | her | it | us | them", "Article" -> "the | a", "Noun" -> "wumpus | pit",
        "VerbPlain" -> "smell | shoot", "VerbThird" -> "smells | shoots")
    )
    List("I smell the wumpus", "it smells the pit", "they shoot it", "he smells me", "I smells the wumpus", "it smell the pit",
      "they shoots it", "he smell me").map(st => ChartParse.parses(pronouns, Grammar.tokenize(st)).nonEmpty) must
      beEqualTo(List(true, true, true, true, false, false, false, false))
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
    // as in the community answer, with an only before a noun that starts with a vowel
    val e1 = Grammar(
      "E1 agreement",
      Grammar.rulesOf("NP" -> "NounPlural | ArticleAny NounPlural | ArticleSg NounSg | AnSg NounSgVowel | ArticleAny NounSgVowel",
        "S" -> "NP Verb"),
      Grammar.lexiconOf("NounSg" -> "wumpus | pit", "NounSgVowel" -> "agent", "NounPlural" -> "agents | wumpuses | pits",
        "ArticleAny" -> "the", "ArticleSg" -> "a | the", "AnSg" -> "an", "Verb" -> "stinks")
    )
    List("agents", "an agent", "agent", "an agents", "a pit", "the agents", "the agent", "a agent", "an pit", "a agents")
      .map(st => ChartParse.parses(e1, Grammar.tokenize(st), "NP").nonEmpty) must
      beEqualTo(List(true, true, false, false, true, true, true, false, false, false))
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
    // as in the community answer
    (accepts(List("a", "a", "b", "b", "c", "c")), accepts(List("a", "a", "b", "b", "b", "c"))) must beEqualTo((true, false))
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

  // 23-Natural-Language-For-Communication/ex_10
  "ch23_ex10: E0 in Chomsky normal form has binary rules only and accepts the same sentences" in {
    val e0  = Grammar.e0
    val cnf = ChomskyNormalForm(e0)
    cnf.rules.values.flatten.forall(rhs => rhs.size == 2 && rhs.forall(s => cnf.rules.contains(s) || cnf.lexicon.contains(s))) must
      beTrue
    cnf.rules.values.flatten.exists(_.contains("S")) must beFalse
    // CYK needs probabilities: 1 for every rule turns it into a recognizer
    val recognizer = ChomskyNormalForm.recognizer(cnf)
    def accepts(g: Grammar, s: List[String]) = ChartParse.parses(g, s).nonEmpty
    // words with the same categories are interchangeable: one of each kind, all strings up to 4
    val kinds = e0.categories.toList.groupMap(_._2.toSet)(_._1).values.map(_.min).toList.sorted
    val strings = (1 to 4).toList.flatMap(n => List.fill(n)(kinds).foldRight(List(List.empty[String]))((ws, rest) => for { w <- ws; r <- rest } yield w :: r))
    val results = strings.map { s =>
      (accepts(e0, s), accepts(cnf, s), CYKParse(s, recognizer).get(("S", 1, s.size)).exists(_._2 > 0))
    }
    results.forall { case (original, converted, cyk) => original == converted && original == cyk } must beTrue
    results.count(_._1) must beGreaterThan(100)
    // as in the community answer: 15 binary rules, 17 words for NP and 12 for VP, and no Pronoun, Name or Verb left
    cnf.rules.values.map(_.size).sum must beEqualTo(15)
    (cnf.lexicon("NP").size, cnf.lexicon("VP").size) must beEqualTo((17, 12))
    Set("Pronoun", "Name", "Verb").intersect(cnf.lexicon.keySet) must beEmpty
    // and longer sentences of E0, generated with a bound on the depth
    val random = new Random(10L)
    def generate(symbol: String, depth: Int): Option[List[String]] =
      if (e0.lexicon.contains(symbol) && (!e0.rules.contains(symbol) || random.nextDouble() < 0.5)) {
        val words = e0.lexicon(symbol)
        Some(List(words(random.nextInt(words.size))))
      } else if (depth == 0) None
      else {
        val alternatives = e0.rules(symbol)
        alternatives(random.nextInt(alternatives.size)).foldLeft(Option(List.empty[String])) { (out, s) =>
          out.flatMap(o => generate(s, depth - 1).map(o ++ _))
        }
      }
    val longer = List.fill(500)(generate("S", 6)).flatten.filter(s => s.size >= 5 && s.size <= 8).take(10)
    longer.size must_== 10
    longer.forall(s => accepts(cnf, s) && CYKParse(s, recognizer).get(("S", 1, s.size)).exists(_._2 > 0)) must beTrue
  }

  // 23-Natural-Language-For-Communication/ex_21
  "ch23_ex21: Viterbi on the phone HMM of [m] finds the best path of probability 1.33358e-5" in {
    // the HMM starts from X_0, so a silent Start state enters Onset
    val states = List("Start", "Onset", "Mid", "End", "Final")
    val transition = Vector(
      Vector(0.0, 1.0, 0.0, 0.0, 0.0),
      Vector(0.0, 0.3, 0.7, 0.0, 0.0),
      Vector(0.0, 0.0, 0.9, 0.1, 0.0),
      Vector(0.0, 0.0, 0.0, 0.4, 0.6),
      Vector(0.0, 0.0, 0.0, 0.0, 1.0)
    )
    val emission = Map(
      "Onset" -> Map("C1" -> 0.5, "C2" -> 0.2, "C3" -> 0.3),
      "Mid"   -> Map("C3" -> 0.2, "C4" -> 0.7, "C5" -> 0.1),
      "End"   -> Map("C4" -> 0.1, "C6" -> 0.5, "C7" -> 0.4)
    )
    val sensor = (1 to 7).map(k => s"C$k").map(c => c -> states.toVector.map(st => emission.getOrElse(st, Map.empty[String, Double]).getOrElse(c, 0.0))).toMap
    val hmm = HiddenMarkovModel(transition, sensor, Vector(1.0, 0.0, 0.0, 0.0, 0.0))
    val ev  = List("C1", "C2", "C3", "C4", "C4", "C6", "C7")
    def joint(path: List[Int]): Double =
      path.zip(ev).foldLeft((1.0, 0)) { case ((p, previous), (state, e)) => (p * transition(previous)(state) * sensor(e)(state), state) }._1
    val (path, probabilities) = Viterbi(ev, hmm)
    val best = List.fill(ev.size)((0 until 5).toList).foldRight(List(List.empty[Int]))((xs, rest) => for { x <- xs; r <- rest } yield x :: r).map(joint).max
    joint(path) must_== best
    path.map(states) must_== List("Onset", "Onset", "Mid", "Mid", "Mid", "End", "End")
    val expected = (0.5 * 0.2 * 0.2 * 0.7 * 0.7 * 0.5 * 0.4) * (0.3 * 0.7 * 0.9 * 0.9 * 0.1 * 0.4)
    best must beCloseTo(expected, expected * 1e-9)
    expected must beCloseTo(1.33358e-5, 1.33358e-10)
    // Viterbi gives the probability of the best path divided by P(C1) = 0.5
    probabilities.last * 0.5 must beCloseTo(expected, expected * 1e-9)
    // as in the community answer: the Viterbi messages, the 5 possible paths, the second best, the total probability,
    // and the best path ending in Final
    probabilities.map(m => math.round(m * 0.5 * 1e9)) must
      beEqualTo(List(500000000L, 30000000L, 4200000L, 2646000L, 1666980L, 83349L, 13336L))
    val paths = List.fill(ev.size)((0 until 5).toList).foldRight(List(List.empty[Int]))((xs, rest) => for { x <- xs; r <- rest } yield x :: r)
      .map(joint).filter(_ > 0).sorted.reverse
    paths.size must beEqualTo(5)
    math.round(paths(1) * 1e8) must beEqualTo(667L)
    math.round(paths.sum * 1e7) must beEqualTo(213L)
    math.round(best * 0.6 * 1e8) must beEqualTo(800L)
  }

  // 23-Natural-Language-For-Communication/ex_19
  "ch23_ex19: the distortions of the phrases of a translation sum to END(f_n) - N" in {
    // d_i = START(f_i) - END(f_{i-1}) - 1, for the French spans (start, end) of the phrases listed in the English order
    def distortions(spans: List[(Int, Int)]): List[Int] = {
      val ends = 0 :: spans.map(_._2)
      spans.zipWithIndex.map { case ((start, _), i) => start - ends(i) - 1 }
    }
    // Figure 23.13: Il y a un (1-4), malodorant (6), wumpus (5), qui dort (7-8), a 2 2 (9-11)
    val figure = List((1, 4), (6, 6), (5, 5), (7, 8), (9, 11))
    (distortions(figure), distortions(figure).sum) must beEqualTo((List(0, 1, -2, 1, 0), 0))
    // "the red car" -> "la voiture rouge": la (1), rouge (3), voiture (2)
    val redCar = List((1, 1), (3, 3), (2, 2))
    (distortions(redCar), distortions(redCar).sum) must beEqualTo((List(0, 1, -2), -1)) // as in the community answer
    // in general the sum is END(f_n) - N
    val lengths = List(1, 2, 1, 3)
    (0 until 4).toList.permutations.forall { order =>
      val starts = order.foldLeft((Map.empty[Int, Int], 1)) { case ((m, pos), k) => (m + (k -> pos), pos + lengths(k)) }._1
      val spans  = (0 until 4).toList.map(k => (starts(k), starts(k) + lengths(k) - 1))
      distortions(spans).sum == spans.last._2 - lengths.sum // as in the community answer
    } must beTrue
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
