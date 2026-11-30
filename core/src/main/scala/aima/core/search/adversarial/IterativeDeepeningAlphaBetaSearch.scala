package aima.core.search.adversarial

import scala.annotation.tailrec

/**
  * Iterative-deepening alpha-beta search (section 5.4.1 of the 3rd edition, 5.3.2 of the 4th edition; no
  * pseudocode in the book), as aima-python's iterative_deepening_alpha_beta_search: [[AlphaBetaCutoffSearch]] with
  * the depth limits 1, 2, 3, ..., returning the move of the deepest search completed when the time is up or the
  * maximum depth is reached, so that a move is always ready, however much time the program is given.
  *
  * The time is the function isTimeRemaining, asked after each search: the search of depth 1 is always completed.
  *
  * @author Donato Meoli
  */
object IterativeDeepeningAlphaBetaSearch {
  import AlphaBetaCutoffSearch.{EvaluationFunction, depthCutoff, withEvaluation}

  def iterativeDeepeningAlphaBetaSearch[PLAYER, STATE, ACTION](
      g: Game[PLAYER, STATE, ACTION],
      noAction: ACTION,
      maxDepth: Int,
      evalFn: EvaluationFunction[PLAYER, STATE],
      isTimeRemaining: () => Boolean = () => true
  ): STATE => ACTION = { (state: STATE) =>
    @tailrec def deepen(d: Int): ACTION = {
      val action = withEvaluation(g, noAction, depthCutoff(g, d), evalFn)(state)
      if (d >= maxDepth || !isTimeRemaining()) action else deepen(d + 1)
    }
    deepen(1)
  }
}
