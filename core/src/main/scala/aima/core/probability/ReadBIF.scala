package aima.core.probability

import scala.collection.mutable.ListBuffer

/** A reader of discrete Bayesian networks written in BIF (the Bayesian Interchange Format of the Bayesian Network
  * Repository, e.g., the car insurance network of aima-data's insurance.bif), after `read_bif` of aima-python.
  *
  * A network is a list of blocks: `variable NAME { type discrete [ k ] { v1, v2, ... }; }` gives the domain of a
  * variable, and `probability ( X | P1, P2, ... ) { (p1, p2, ...) x1, x2, ...; ... }` gives the row of the
  * conditional probability table of X for each combination of values of its parents (in the order of the header),
  * or `table x1, x2, ...;` for a variable without parents. The values of a row follow the order of the domain. Line
  * comments starting with // are skipped. The nodes are put in topological order, since the order of the BIF file
  * need not be one.
  *
  * @author Donato Meoli
  */
object ReadBIF {

  private val punctuation: Set[Char] = "{}()[],;|".toSet

  /** The words and the punctuation marks of the text, without blanks and comments. */
  def tokenize(text: String): List[String] = {
    val tokens = ListBuffer.empty[String]
    val n      = text.length
    var i      = 0
    while (i < n) {
      val c = text.charAt(i)
      if (c.isWhitespace) i += 1
      else if (c == '/' && i + 1 < n && text.charAt(i + 1) == '/') {
        while (i < n && text.charAt(i) != '\n') i += 1
      } else if (punctuation.contains(c)) {
        tokens += c.toString
        i += 1
      } else {
        val start = i
        while (i < n && !text.charAt(i).isWhitespace && !punctuation.contains(text.charAt(i))) i += 1
        tokens += text.substring(start, i)
      }
    }
    tokens.toList
  }

  /** The Bayesian network written in BIF in the text, whose values are the names of the values in the file. */
  def apply(text: String): BayesNet[String] = {
    val tokens = tokenize(text).toVector

    // the index of the brace that closes the one opened at the index open
    def closing(open: Int): Int = {
      var depth = 0
      var i     = open
      var end   = -1
      while (end < 0 && i < tokens.size) {
        if (tokens(i) == "{") depth += 1
        else if (tokens(i) == "}") {
          depth -= 1
          if (depth == 0) end = i
        }
        i += 1
      }
      if (end < 0) throw new IllegalArgumentException("unbalanced braces in the BIF text") else end
    }

    def words(ts: Vector[String]): List[String] = ts.filterNot(_ == ",").toList

    // the statements separated by semicolons
    def statements(ts: Vector[String]): List[Vector[String]] =
      ts.foldLeft(List(Vector.empty[String])) { (acc, t) =>
          if (t == ";") Vector.empty[String] :: acc else (acc.head :+ t) :: acc.tail
        }
        .reverse
        .filter(_.nonEmpty)

    val domains = ListBuffer.empty[(String, List[String])]
    val tables  = ListBuffer.empty[(String, List[String], Map[List[String], List[Double]])]
    var i       = 0
    while (i < tokens.size) {
      tokens(i) match {
        case "variable" =>
          val end    = closing(i + 2)
          val body   = tokens.slice(i + 3, end)
          val open   = body.indexOf("{")
          val values = words(body.slice(open + 1, body.indexOf("}", open)))
          domains += ((tokens(i + 1), values))
          i = end + 1
        case "probability" =>
          val close  = tokens.indexOf(")", i)
          val header = words(tokens.slice(i + 2, close))
          val (child, parents) = header match {
            case x :: "|" :: ps => (x, ps)
            case x :: _         => (x, Nil)
            case Nil            => throw new IllegalArgumentException("a probability block without its variable")
          }
          val end = closing(close + 1)
          val rows = statements(tokens.slice(close + 2, end)).flatMap { statement =>
            statement.headOption match {
              case Some("table") => List((List.empty[String], words(statement.tail).map(_.toDouble)))
              case Some("(") =>
                val rowEnd = statement.indexOf(")")
                List((words(statement.slice(1, rowEnd)), words(statement.drop(rowEnd + 1)).map(_.toDouble)))
              case _ => Nil
            }
          }
          tables += ((child, parents, rows.toMap))
          i = end + 1
        case _ => i += 1
      }
    }

    val domain = domains.toMap
    val byName = tables.map(t => (t._1, t)).toMap
    def randomVariable(name: String): RandomVariable[String] = RandomVariable(name, domain(name))

    def visit(name: String, ordered: List[String]): List[String] =
      if (ordered.contains(name)) ordered
      else byName(name)._2.foldLeft(ordered)((acc, parent) => visit(parent, acc)) :+ name

    val order = tables.map(_._1).foldLeft(List.empty[String])((acc, name) => visit(name, acc))
    BayesNet(order.map { name =>
      val (_, parents, rows) = byName(name)
      BayesNode(randomVariable(name), parents.map(randomVariable), rows.map {
        case (row, ps) => (row, domain(name).zip(ps).toMap)
      })
    })
  }
}
