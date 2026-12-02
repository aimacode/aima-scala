package aima.core.logic.symbolic

import org.specs2.mutable.Specification

/**
  * The symbolic differentiation of section 9.5, with the examples of the doctests of aima-python.
  *
  * @author Donato Meoli
  */
class ExprSpec extends Specification {
  import Expr._

  private val x = Sym("x")

  "diff" should {
    "differentiate x * x into ((x * 1) + (x * 1))" in {
      diff(x * x, x).toString must beEqualTo("((x * 1) + (x * 1))")
    }
    "carry out the operations on two numbers at once" in {
      diff(Num(2) * x, x) must beEqualTo(Num(2) + x * Num(0))
    }
  }

  "d" should {
    "simplify the derivative of x * x - x into ((2 * x) - 1)" in {
      d(x * x - x, x).toString must beEqualTo("((2 * x) - 1)")
    }
    "agree with central differences" in {
      List(x * x - x, (x ** 3) + Num(2) * x, (x + 1) / (x * x), log(x * x), x ** x).forall { e =>
        List(0.7, 1.3, 2.5).forall { p =>
          val h       = 1e-6
          val numeric = (evaluate(e, p + h) - evaluate(e, p - h)) / (2 * h)
          math.abs(evaluate(d(e, x), p) - numeric) <= math.max(1e-4 * math.abs(numeric), 1e-6)
        }
      } must beTrue
    }
  }

  "simp" should {
    "remove the neutral elements and fold x + x, x - x and x / x" in {
      List(x + 0, Num(0) + x, x * 1, x - 0, x + x, x - x, x / x, x ** 1, x ** 0).map(simp) must
        beEqualTo(List(x, x, x, x, Num(2) * x, Num(0), Num(1), x, Num(1)))
    }
  }
}
