package aima.core.exercises

import aima.core.learning.knowledge.{Constant, FOILKnowledgeBase, HornClause, Literal, Substitution, Variable}
import aima.core.logic.fol.{AtomicSentence, CNFConverter, FOLResolution, ForAll, Predicate, Constant => FOLConstant, Variable => FOLVariable}
import org.specs2.mutable.Specification

/**
 * Tests of the exercises of chapter 19 (Knowledge in Learning) of aima-exercises.
 *
 * @author Donato Meoli
 */
class Exercises19Spec extends Specification {

  // 19-Knowledge-In-Learning/ex_1
  "ch19_ex1: from the determination of language by nationality, resolution derives that Fernando speaks Portuguese" in {
    val (x, y, n, l) = (FOLVariable("x"), FOLVariable("y"), FOLVariable("n"), FOLVariable("l"))
    def atom(name: String, args: aima.core.logic.fol.Term*): AtomicSentence = AtomicSentence(Predicate(name, args.toList))
    val (fernando, other, brazil, portuguese) =
      (FOLConstant("Fernando"), FOLConstant("Other"), FOLConstant("Brazil"), FOLConstant("Portuguese"))
    val determination = ForAll(x, ForAll(y, ForAll(n, ForAll(l,
      (atom("Nationality", x, n) & atom("Nationality", y, n) & atom("Language", x, l)) ==> atom("Language", y, l)))))
    val clauses = CNFConverter(
      List(determination, atom("Nationality", fernando, brazil), atom("Nationality", other, brazil), atom("Language", other, portuguese))
    )
    FOLResolution(clauses, List(Predicate("Language", List(fernando, portuguese)))) must beTrue
    FOLResolution(clauses, List(Predicate("Language", List(fernando, brazil)))) must beFalse
  }

  // 19-Knowledge-In-Learning/ex_8
  "ch19_ex8: FOIL learns Ancestor clauses that cover every ancestor pair of a family and no other pair" in {
    val parents = List(
      "Elizabeth" -> "Anne", "Elizabeth" -> "Andrew", "Philip" -> "Anne", "Philip" -> "Andrew",
      "Anne" -> "Peter", "Anne" -> "Zara", "Mark" -> "Peter", "Mark" -> "Zara",
      "Andrew" -> "Beatrice", "Andrew" -> "Eugenie", "Sarah" -> "Beatrice", "Sarah" -> "Eugenie"
    )
    val people = parents.flatMap { case (a, b) => List(a, b) }.distinct
    val kb     = FOILKnowledgeBase(parents.map { case (a, b) => Literal("Parent", List(Constant(a), Constant(b))) })
    def closure(pairs: Set[(String, String)]): Set[(String, String)] = {
      val next = pairs ++ pairs.flatMap { case (a, b) => parents.collect { case (c, d) if b == c => (a, d) } }
      if (next == pairs) pairs else closure(next)
    }
    val ancestors = closure(parents.toSet)
    val (x, y)    = (Variable("x"), Variable("y"))
    def binding(pair: (String, String)): Substitution = Map(x -> Constant(pair._1), y -> Constant(pair._2))
    val all       = for { a <- people; b <- people if a != b } yield (a, b)
    val positive  = all.filter(ancestors.contains).map(binding)
    val negative  = all.filterNot(ancestors.contains).map(binding)
    val (clauses, _) = kb.foil(positive, negative, Literal("Ancestor", List(x, y)))
    clauses must not(beEmpty)

    // the pairs the clauses derive, until a fixed point, since a clause may use Ancestor itself
    def covers(current: FOILKnowledgeBase, clause: HornClause, pair: (String, String)): Boolean =
      clause.body.foldLeft(List(binding(pair)))((examples, literal) => examples.flatMap(current.extendExample(_, literal))).nonEmpty
    def derive(derived: Set[(String, String)]): Set[(String, String)] = {
      val current = derived.foldLeft(kb) { case (k, (a, b)) => k.tell(Literal("Ancestor", List(Constant(a), Constant(b)))) }
      val next    = derived ++ all.filter(pair => clauses.exists(covers(current, _, pair)))
      if (next == derived) derived else derive(next)
    }
    derive(Set.empty) must beEqualTo(ancestors)
  }
}
