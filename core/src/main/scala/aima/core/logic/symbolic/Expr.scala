package aima.core.logic.symbolic

import scala.language.implicitConversions

/**
  * Arithmetic expressions over numbers and symbols, for the symbolic differentiation of section 9.5 (diff, simp and
  * d of aima-python's logic.py): an operation on two numbers is carried out at once, any other builds an expression.
  *
  * @author Donato Meoli
  */
sealed trait Expr {
  def +(o: Expr): Expr  = Expr.op("+", this, o)
  def -(o: Expr): Expr  = Expr.op("-", this, o)
  def *(o: Expr): Expr  = Expr.op("*", this, o)
  def /(o: Expr): Expr  = Expr.op("/", this, o)
  def **(o: Expr): Expr = Expr.op("**", this, o)
  def unary_- : Expr = this match {
    case Num(n) => Num(-n)
    case _      => Op("-", List(this))
  }
}

final case class Num(n: Double) extends Expr {
  override def toString: String = if (n == math.rint(n) && !n.isInfinite) n.toLong.toString else n.toString
}

final case class Sym(name: String) extends Expr {
  override def toString: String = name
}

final case class Op(name: String, args: List[Expr]) extends Expr {
  override def toString: String = args match {
    case List(a)    => if (name == "-") s"-$a" else s"$name($a)"
    case List(a, b) => s"($a $name $b)"
    case _          => s"$name(${args.mkString(", ")})"
  }
}

object Expr {
  implicit def number(n: Int): Expr = Num(n.toDouble)

  /** The operation on two expressions, carried out at once on two numbers. */
  def op(name: String, a: Expr, b: Expr): Expr = (a, b) match {
    case (Num(x), Num(y)) =>
      Num(name match {
        case "+" => x + y
        case "-" => x - y
        case "*" => x * y
        case "/" => x / y
        case _   => math.pow(x, y)
      })
    case _ => Op(name, List(a, b))
  }

  def log(e: Expr): Expr = Op("log", List(e))

  /** The symbolic derivative dy/dx, not simplified. */
  def diff(y: Expr, x: Expr): Expr =
    if (y == x) Num(1)
    else
      y match {
        case Op(o, args) =>
          val (u, v) = (args.head, args.last)
          o match {
            case "+"                         => diff(u, x) + diff(v, x)
            case "-" if args.size == 1       => -diff(u, x)
            case "-"                         => diff(u, x) - diff(v, x)
            case "*"                         => u * diff(v, x) + v * diff(u, x)
            case "/"                         => (v * diff(u, x) - u * diff(v, x)) / (v * v)
            case "**" if v.isInstanceOf[Num] => v * (u ** (v - 1)) * diff(u, x)
            case "**"                        => v * (u ** (v - 1)) * diff(u, x) + (u ** v) * log(u) * diff(v, x)
            case "log"                       => diff(u, x) / u
            case _                           => throw new IllegalArgumentException(s"Unknown op: $o in diff($y, $x)")
          }
        case _ => Num(0)
      }

  private def isZero(e: Expr): Boolean = e == Num(0)
  private def isOne(e: Expr): Boolean  = e == Num(1)

  /** The expression simplified by the rules of simp: neutral and absorbing elements, x + x, x - x, x * x and x / x. */
  def simp(e: Expr): Expr = e match {
    case Op(o, raw) =>
      val args   = raw.map(simp)
      val (u, v) = (args.head, args.last)
      val simplified: Option[Expr] = o match {
        case "+" =>
          if (isZero(v)) Some(u)
          else if (isZero(u)) Some(v)
          else if (u == v) Some(Num(2) * u)
          else if (u == -v || v == -u) Some(Num(0))
          else None
        case "-" if args.size == 1 =>
          u match {
            case Num(n)               => Some(Num(-n))
            case Op("-", List(inner)) => Some(inner)
            case _                    => None
          }
        case "-" =>
          if (isZero(v)) Some(u)
          else if (isZero(u)) Some(-v)
          else if (u == v) Some(Num(0))
          else if (u == -v || v == -u) Some(Num(2) * u)
          else None
        case "*" =>
          if (isZero(u) || isZero(v)) Some(Num(0))
          else if (isOne(u)) Some(v)
          else if (isOne(v)) Some(u)
          else if (u == v) Some(u ** Num(2))
          else None
        case "/" =>
          if (isZero(u)) Some(Num(0))
          else if (isZero(v)) Some(Sym("Undefined"))
          else if (u == v) Some(Num(1))
          else if (u == -v || v == -u) Some(Num(-1))
          else None
        case "**" =>
          if (isZero(u)) Some(Num(0))
          else if (isZero(v)) Some(Num(1))
          else if (isOne(u)) Some(Num(1))
          else if (isOne(v)) Some(u)
          else None
        case "log" => if (isOne(u)) Some(Num(0)) else None
        case _     => throw new IllegalArgumentException(s"Unknown op: $o")
      }
      simplified.getOrElse(Op(o, args))
    case other => other
  }

  /** Differentiate and then simplify. */
  def d(y: Expr, x: Expr): Expr = simp(diff(y, x))

  /** The value of the expression with every symbol equal to x. */
  def evaluate(e: Expr, x: Double): Double = e match {
    case Num(n)             => n
    case Sym(_)             => x
    case Op("log", List(a)) => math.log(evaluate(a, x))
    case Op("-", List(a))   => -evaluate(a, x)
    case Op(o, List(a, b)) =>
      val (p, q) = (evaluate(a, x), evaluate(b, x))
      o match {
        case "+" => p + q
        case "-" => p - q
        case "*" => p * q
        case "/" => p / q
        case _   => math.pow(p, q)
      }
    case _ => Double.NaN
  }
}
