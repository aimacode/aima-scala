package aima.core.logic.fol

/**
  * <pre>
  * procedure APPEND(ax, y, az, continuation)
  *
  *   trail &larr; GLOBAL-TRAIL-POINTER()
  *   if ax = [ ] and UNIFY(y, az) then CALL(continuation)
  *   RESET-TRAIL(trail)
  *   a, x, z &larr; NEW-VARIABLE(), NEW-VARIABLE(), NEW-VARIABLE()
  *   if UNIFY(ax, [a] + x) and UNIFY(az, [a | z]) then APPEND(x, y, z, continuation)
  * </pre>
  *
  * Figure 9.8 (3rd and 4th edition): the result of compiling the Prolog predicate
  * Append(ax, y, az), true when the list az is the list ax followed by the list y.
  *
  * Lists are terms built with the constant [] and the function Cons(head, tail). The bindings are an immutable
  * substitution passed along, so the trail needs no reset: the second clause starts again from the &theta; the
  * procedure received. A continuation maps the substitution of a solution to the solutions of the rest of the
  * program, and the call returns them all, lazily.
  *
  * @author Donato Meoli
  */
object Append {

  val EmptyList: Term = Constant("[]")

  def cons(head: Term, tail: Term): Term = Function("Cons", List(head, tail))

  /** The term for the list of the given elements. */
  def list(elements: Term*): Term = elements.foldRight(EmptyList)(cons)

  /** The substitutions that make Append(ax, y, az) true. */
  def apply(ax: Term, y: Term, az: Term): LazyList[Substitution] = append(ax, y, az, Map.empty, 0)(LazyList(_))

  def append(ax: Term, y: Term, az: Term, theta: Substitution, depth: Int)(
      continuation: Substitution => LazyList[Substitution]
  ): LazyList[Substitution] = {
    val first = Unify.terms(ax, EmptyList, Some(theta)).flatMap(t => Unify.terms(y, az, Some(t))) match {
      case Some(t) => continuation(t)
      case None    => LazyList.empty[Substitution]
    }
    val a = Variable(s"a#$depth")
    val x = Variable(s"x#$depth")
    val z = Variable(s"z#$depth")
    first.lazyAppendedAll(
      Unify.terms(ax, cons(a, x), Some(theta)).flatMap(t => Unify.terms(az, cons(a, z), Some(t))) match {
        case Some(t) => append(x, y, z, t, depth + 1)(continuation)
        case None    => LazyList.empty[Substitution]
      }
    )
  }
}
