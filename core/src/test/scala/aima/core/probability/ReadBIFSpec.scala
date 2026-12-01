package aima.core.probability

import org.specs2.mutable.Specification

// outside the specification, whose implicit conversions make StringOps calls on literals ambiguous
/**
 * @author Donato Meoli
 */
object BurglaryBIF {
  // the burglary network of figure 13.2 (4th edition), with the tables of the children before those of the parents
  val text: String =
    """network burglary {
      |}
      |variable Burglary {
      |  type discrete [ 2 ] { true, false };
      |}
      |variable Earthquake {
      |  type discrete [ 2 ] { true, false };
      |}
      |variable Alarm {
      |  type discrete [ 2 ] { true, false };
      |}
      |variable JohnCalls {
      |  type discrete [ 2 ] { true, false };
      |}
      |variable MaryCalls {
      |  type discrete [ 2 ] { true, false };
      |}
      |// the alarm, with its two parents
      |probability ( Alarm | Burglary, Earthquake ) {
      |  (true, true) 0.95, 0.05;
      |  (true, false) 0.94, 0.06;
      |  (false, true) 0.29, 0.71;
      |  (false, false) 0.001, 0.999;
      |}
      |probability ( JohnCalls | Alarm ) {
      |  (true) 0.9, 0.1;
      |  (false) 0.05, 0.95;
      |}
      |probability ( MaryCalls | Alarm ) {
      |  (true) 0.7, 0.3;
      |  (false) 0.01, 0.99;
      |}
      |probability ( Burglary ) {
      |  table 0.001, 0.999;
      |}
      |probability ( Earthquake ) {
      |  table 0.002, 0.998;
      |}
      |""".stripMargin
}

class ReadBIFSpec extends Specification {

  val net: BayesNet[String] = ReadBIF(BurglaryBIF.text)

  def variableNamed(name: String): RandomVariable[String] = net.variables.find(_.name == name).get

  "Read-BIF" should {
    "split the text into words and punctuation, skipping the comments" in {
      ReadBIF.tokenize("probability ( A | B ) { // a comment\n table 0.5, 0.5; }") must_==
        List("probability", "(", "A", "|", "B", ")", "{", "table", "0.5", ",", "0.5", ";", "}")
    }
    "read the five variables and put the parents before their children" in {
      val names = net.variables.map(_.name)
      (names must haveSize(5)) and
        (names.indexOf("Burglary") < names.indexOf("Alarm") must beTrue) and
        (names.indexOf("Earthquake") < names.indexOf("Alarm") must beTrue) and
        (names.indexOf("Alarm") < names.indexOf("JohnCalls") must beTrue)
    }
    "read the domains and the rows of the conditional probability tables" in {
      val alarm = net.node(variableNamed("Alarm"))
      (variableNamed("Burglary").domain must_== List("true", "false")) and
        (alarm.parents.map(_.name) must_== List("Burglary", "Earthquake")) and
        (alarm.cpt(List("true", "false"))("true") must beCloseTo(0.94 +/- 1e-12)) and
        (net.node(variableNamed("Earthquake")).cpt(Nil)("false") must beCloseTo(0.998 +/- 1e-12))
    }
    "give P(Burglary | JohnCalls, MaryCalls) = <0.284, 0.716> by enumeration" in {
      val e: Event[String] = Map(variableNamed("JohnCalls") -> "true", variableNamed("MaryCalls") -> "true")
      EnumerationAsk(variableNamed("Burglary"), e, net)("true") must beCloseTo(0.284 +/- 0.001)
    }
  }

  "The insurance network of aima-data read from its BIF file" should {
    val insurance = ReadBIF(aima.data.AimaTestData.insurance)
    def named(name: String): RandomVariable[String] = insurance.variables.find(_.name == name).get

    "have its 27 variables, each after its parents" in {
      (insurance.variables must haveSize(27)) and
        (insurance.nodes.zipWithIndex.forall {
          case (node, i) => node.parents.forall(parent => insurance.variables.indexOf(parent) < i)
        } must beTrue)
    }
    "read the domains and the tables of Age and SocioEcon" in {
      (named("Age").domain must_== List("Adolescent", "Adult", "Senior")) and
        (insurance.node(named("Age")).cpt(Nil)("Adult") must beCloseTo(0.6 +/- 1e-12)) and
        (insurance.node(named("SocioEcon")).cpt(List("Adolescent"))("UpperMiddle") must beCloseTo(0.19 +/- 1e-12))
    }
  }
}
