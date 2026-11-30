package aima.core.logic.fol

/**
  * <pre>
  * function FOL-BC-ASK(KB, query) returns a generator of substitutions
  *   return FOL-BC-OR(KB, query, { })
  *
  * function FOL-BC-OR(KB, goal, &theta;) returns a substitution
  *   for each rule in FETCH-RULES-FOR-GOAL(KB, goal) do
  *     (lhs &rArr; rhs) &larr; STANDARDIZE-VARIABLES(rule)
  *     for each &theta;' in FOL-BC-AND(KB, lhs, UNIFY(rhs, goal, &theta;)) do
  *       yield &theta;'
  *
  * function FOL-BC-AND(KB, goals, &theta;) returns a substitution
  *   if &theta; = failure then return
  *   else if LENGTH(goals) = 0 then yield &theta;
  *   else
  *     first,rest &larr; FIRST(goals), REST(goals)
  *     for each &theta;' in FOL-BC-OR(KB, SUBST(&theta;, first), &theta;) do
  *       for each &theta;'' in FOL-BC-AND(KB, rest, &theta;') do
  *         yield &theta;''
  * </pre>
  *
  * Figure 9.6 (3rd and 4th edition): a simple backward-chaining algorithm for first-order knowledge bases. The
  * generators are lazy lists; each call of FOL-BC-OR gets a distinct identifier, so that the variables of the rules
  * it uses are renamed apart from those of every other call.
  *
  * @author Donato Meoli
  */
object FOLBCAsk {

  def apply(kb: List[DefiniteClause], query: Predicate): LazyList[Substitution] = folBcOr(kb, query, Map.empty, "0")

  def folBcOr(kb: List[DefiniteClause], goal: Predicate, theta: Substitution, id: String): LazyList[Substitution] =
    LazyList.from(fetchRulesForGoal(kb, goal).zipWithIndex).flatMap {
      case (rule, i) =>
        val standardized = rule.standardize(s"$id.$i")
        folBcAnd(kb, standardized.premises, Unify.atoms(standardized.conclusion, goal, Some(theta)), s"$id.$i")
    }

  def folBcAnd(
      kb: List[DefiniteClause],
      goals: List[Predicate],
      theta: Option[Substitution],
      id: String
  ): LazyList[Substitution] = theta match {
    case None => LazyList.empty
    case Some(th) =>
      goals match {
        case Nil => LazyList(th)
        case first :: rest =>
          folBcOr(kb, Subst.atom(th, first), th, s"$id/${rest.size}").flatMap(t => folBcAnd(kb, rest, Some(t), id))
      }
  }

  /** The clauses whose conclusion has the predicate symbol of the goal. */
  def fetchRulesForGoal(kb: List[DefiniteClause], goal: Predicate): List[DefiniteClause] =
    kb.filter(c => c.conclusion.name == goal.name && c.conclusion.args.size == goal.args.size)
}
