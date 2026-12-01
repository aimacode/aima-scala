package aima.core.search.problems

import aima.core.search.csp.CSP

/** The n-queens problem as a CSP: variable i is the queen in column i, its value is the row of the queen, and no
  * two queens share a row or a diagonal.
  *
  * @author Donato Meoli
  */
object NQueens {

  def apply(n: Int): CSP[Int, Int] = {
    val columns = (0 until n).toList
    CSP[Int, Int](
      columns,
      columns.map(column => column -> columns).toMap,
      columns.map(column => column -> columns.filterNot(_ == column)).toMap,
      (a, rowA, b, rowB) => a == b || (rowA != rowB && a + rowA != b + rowB && a - rowA != b - rowB)
    )
  }
}
