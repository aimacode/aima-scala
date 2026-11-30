package aima.core.search.problems

import aima.core.search.csp.{Constraint, NaryCSP}

/** Cryptarithmetic puzzles as n-ary CSPs (section 6.1.3 of the 3rd edition, 6.1.3 of the 4th): the letters are all
  * different digits, the leading ones not zero, and the column additions hold with the carries C<sub>1</sub>,
  * C<sub>2</sub>, ...
  *
  * From aima-python's csp.py (two_two_four, send_more_money).
  *
  * @author Donato Meoli
  */
object Cryptarithmetic {

  private val digits: List[Int]  = (0 to 9).toList
  private val nonZero: List[Int] = (1 to 9).toList
  private val carry: List[Int]   = List(0, 1)

  private def column(scope: List[String], name: String)(
      holds: PartialFunction[List[Int], Boolean]
  ): Constraint[String, Int] =
    Constraint[String, Int](scope, values => holds.applyOrElse(values, (_: List[Int]) => false), name)

  /** TWO + TWO = FOUR (figure 6.2). */
  val twoTwoFour: NaryCSP[String, Int] = NaryCSP(
    List(
      "T"  -> nonZero,
      "F"  -> nonZero,
      "W"  -> digits,
      "O"  -> digits,
      "U"  -> digits,
      "R"  -> digits,
      "C1" -> carry,
      "C2" -> carry,
      "C3" -> carry
    ),
    List(
      Constraint.allDiff[String, Int](List("T", "F", "W", "O", "U", "R")),
      column(List("O", "R", "C1"), "O+O=R+10*C1") { case List(o, r, c1)              => o + o == r + 10 * c1 },
      column(List("W", "U", "C1", "C2"), "C1+W+W=U+10*C2") { case List(w, u, c1, c2) => c1 + w + w == u + 10 * c2 },
      column(List("T", "O", "C2", "C3"), "C2+T+T=O+10*C3") { case List(t, o, c2, c3) => c2 + t + t == o + 10 * c3 },
      column(List("F", "C3"), "F=C3") { case List(f, c3)                             => f == c3 }
    )
  )

  /** SEND + MORE = MONEY. */
  val sendMoreMoney: NaryCSP[String, Int] = NaryCSP(
    List(
      "S"  -> nonZero,
      "M"  -> nonZero,
      "E"  -> digits,
      "N"  -> digits,
      "D"  -> digits,
      "O"  -> digits,
      "R"  -> digits,
      "Y"  -> digits,
      "C1" -> carry,
      "C2" -> carry,
      "C3" -> carry,
      "C4" -> carry
    ),
    List(
      Constraint.allDiff[String, Int](List("S", "E", "N", "D", "M", "O", "R", "Y")),
      column(List("D", "E", "Y", "C1"), "D+E=Y+10*C1") { case List(d, e, y, c1) => d + e == y + 10 * c1 },
      column(List("N", "R", "E", "C1", "C2"), "C1+N+R=E+10*C2") {
        case List(n, r, e, c1, c2) => c1 + n + r == e + 10 * c2
      },
      column(List("E", "O", "N", "C2", "C3"), "C2+E+O=N+10*C3") {
        case List(e, o, n, c2, c3) => c2 + e + o == n + 10 * c3
      },
      column(List("S", "M", "O", "C3", "C4"), "C3+S+M=O+10*C4") {
        case List(s, m, o, c3, c4) => c3 + s + m == o + 10 * c4
      },
      column(List("M", "C4"), "M=C4") { case List(m, c4) => m == c4 }
    )
  )
}
