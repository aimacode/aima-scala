package aima.core.multiagent

/** Voting procedures of social choice theory (section 18.4 of the 4th edition), after aima-python's
  * game_theory.py.
  *
  * The preferences are a list of ballots, each ranking the same candidates from the most to the least preferred.
  * Ties between candidates go to the one that appears first in the ballots. No ballots elect nobody, so every rule
  * returns None on an empty list of preferences.
  *
  * @author Donato Meoli
  */
object SocialChoice {

  /** The plurality winner: the candidate ranked first by the most voters. */
  def pluralityWinner[C](preferences: List[List[C]]): Option[C] = {
    val firsts = preferences.flatMap(_.headOption)
    firsts.distinct.maxByOption(c => firsts.count(_ == c))
  }

  /** The winner of the Borda count: with k candidates, a voter gives k points to its first choice, k &minus; 1 to
    * the second and so on down to 1 for the last, and the candidate with the most points wins.
    */
  def bordaWinner[C](preferences: List[List[C]]): Option[C] = {
    val points = preferences.flatMap(ballot => ballot.zipWithIndex.map { case (c, rank) => (c, ballot.size - rank) })
    points.map(_._1).distinct.maxByOption(c => points.collect { case (`c`, p) => p }.sum)
  }

  /** The Condorcet winner, the candidate that a majority of the voters prefers to each other candidate, if any: there
    * is none when the majority preferences are cyclic (Condorcet's paradox).
    */
  def condorcetWinner[C](preferences: List[List[C]]): Option[C] = {
    def beats(a: C, b: C): Boolean =
      2 * preferences.count(ballot => ballot.indexOf(a) < ballot.indexOf(b)) > preferences.size
    val candidates = preferences.headOption.getOrElse(Nil)
    candidates.find(a => candidates.forall(b => a == b || beats(a, b)))
  }
}
