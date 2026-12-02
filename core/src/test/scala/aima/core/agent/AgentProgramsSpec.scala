package aima.core.agent

import org.specs2.mutable.Specification

/**
  * The agent programs of chapter 2 on the two-square vacuum world, with percepts (location, status) and the actions
  * Left, Right and Suck, written against the generic traits rather than the vacuum agents of the environment.
  *
  * @author Donato Meoli
  */
class AgentProgramsSpec extends Specification {

  type Percept = (String, String)

  // the partial tabulation of figure 2.3
  val table: Map[List[Percept], String] = Map(
    List(("A", "Clean"))                   -> "Right",
    List(("A", "Dirty"))                   -> "Suck",
    List(("B", "Clean"))                   -> "Left",
    List(("B", "Dirty"))                   -> "Suck",
    List(("A", "Clean"), ("A", "Clean"))   -> "Right",
    List(("A", "Clean"), ("A", "Dirty"))   -> "Suck",
    List(("A", "Dirty"), ("A", "Clean"))   -> "Right",
    List(("A", "Clean"), ("B", "Dirty"))   -> "Suck",
    List(("A", "Clean"), ("B", "Clean"))   -> "Left",
    List(("A", "Clean"), ("A", "Clean"), ("A", "Dirty")) -> "Suck"
  )

  def tableDriven: TableDrivenAgentProgram[Percept, String] = new TableDrivenAgentProgram[Percept, String] {
    val lookupTable: LookupTable = sequence => table.getOrElse(sequence, "NoOp")
  }

  "The table-driven agent program of figure 2.7" should {
    "look up the whole percept sequence, not the last percept" in {
      val program = tableDriven
      val actions = List(("A", "Clean"), ("A", "Clean"), ("A", "Dirty")).map(program.agentFunction)
      (actions must_== List("Right", "Right", "Suck")) and
        (program.percepts.toList must_== List(("A", "Clean"), ("A", "Clean"), ("A", "Dirty")))
    }
    "answer differently to the same percept after a different history" in {
      val first  = tableDriven
      val second = tableDriven
      first.agentFunction(("A", "Clean"))
      second.agentFunction(("A", "Dirty"))
      (first.agentFunction(("A", "Dirty")) must_== "Suck") and (second.agentFunction(("A", "Clean")) must_== "Right")
    }
    "look up a sequence missing from the table as a whole, getting the default of the table" in {
      val looked  = scala.collection.mutable.ListBuffer.empty[List[Percept]]
      val program = new TableDrivenAgentProgram[Percept, String] {
        val lookupTable: LookupTable = sequence => {
          looked += sequence
          table.getOrElse(sequence, "NoOp")
        }
      }
      program.agentFunction(("B", "Clean"))
      // the last percept alone is in the table, with the action Left
      (program.agentFunction(("B", "Clean")) must_== "NoOp") and
        (looked.toList.last must_== List(("B", "Clean"), ("B", "Clean")))
    }
    "do nothing with an empty table" in {
      val program = new TableDrivenAgentProgram[Percept, String] {
        val lookupTable: LookupTable = sequence => Map.empty[List[Percept], String].getOrElse(sequence, "NoOp")
      }
      List(("A", "Dirty"), ("B", "Clean")).map(program.agentFunction) must_== List("NoOp", "NoOp")
    }
  }

  "The simple reflex agent program of figure 2.10" should {
    // INTERPRET-INPUT keeps the status; the condition-action rules act on it and on the location
    val program = new SimpleReflexAgentProgram[Percept, String, (String, Boolean)] {
      val interpretInput: InterpretInput = { case (location, status) => (location, status == "Dirty") }
      val rules: RuleMatch = {
        case (_, true)    => "Suck"
        case ("A", false) => "Right"
        case _            => "Left"
      }
    }

    "act on the current percept only, as the reflex vacuum agent of figure 2.8" in {
      List(("A", "Dirty"), ("A", "Clean"), ("B", "Dirty"), ("B", "Clean"), ("A", "Clean"))
        .map(program.agentFunction) must_== List("Suck", "Right", "Suck", "Left", "Right")
    }
    "apply the last, catch-all rule to a location it does not know" in {
      program.agentFunction(("C", "Clean")) must_== "Left"
    }
    "apply the first of two rules that match the same state" in {
      // a dirty square in A matches both the rule of the dirt and the rule of A, and the first one wins
      program.agentFunction(("A", "Dirty")) must_== "Suck"
    }
    "always apply the only rule of a program without other rules" in {
      val noRules = new SimpleReflexAgentProgram[Percept, String, (String, Boolean)] {
        val interpretInput: InterpretInput = { case (location, status) => (location, status == "Dirty") }
        val rules: RuleMatch               = _ => "NoOp"
      }
      List(("A", "Dirty"), ("B", "Clean")).map(noRules.agentFunction) must_== List("NoOp", "NoOp")
    }
  }

  "The model-based reflex agent program of figure 2.12" should {
    // the state is the location and the squares known to be clean, which the model updates after a Suck: once both
    // squares are known to be clean, the agent stops
    def modelBased: ModelBasedReflexAgentProgram[Percept, String, (String, Set[String])] =
      new ModelBasedReflexAgentProgram[Percept, String, (String, Set[String])] {
        def initialState: (String, Set[String]) = ("A", Set.empty)
        def noAction: String                    = "NoOp"
        val model: Model = {
          case ((location, clean), "Suck") => (location, clean + location)
          case (state, _)                  => state
        }
        val updateState: UpdateState = {
          case (state, action, (location, status), model) =>
            val (_, clean) = model(state, action)
            if (status == "Clean") (location, clean + location) else (location, clean - location)
        }
        val rules: RuleMatch = {
          case (_, clean) if clean == Set("A", "B") => "NoOp"
          case (location, clean) if !clean.contains(location) => "Suck"
          case ("A", _) => "Right"
          case _        => "Left"
        }
      }

    "remember the squares it saw clean and stop when both are" in {
      val program = modelBased
      val actions = List(("A", "Dirty"), ("A", "Clean"), ("B", "Clean"), ("B", "Clean")).map(program.agentFunction)
      (actions must_== List("Suck", "Right", "NoOp", "NoOp")) and (program.state must_== (("B", Set("A", "B"))))
    }
    "move on from a location it does not know, once it is clean" in {
      modelBased.agentFunction(("C", "Clean")) must_== "Left"
    }
    "keep moving while a square is not known to be clean" in {
      val program = modelBased
      List(("B", "Clean"), ("A", "Dirty"), ("A", "Clean")).map(program.agentFunction) must_==
        List("Left", "Suck", "NoOp")
    }
  }

  "The random agent program" should {
    "always choose its only action" in {
      val program = new RandomAgentProgram[Percept, String](List("Suck"), new scala.util.Random(1L))
      List(("A", "Dirty"), ("B", "Clean"), ("A", "Clean")).map(program.agentFunction) must_== List.fill(3)("Suck")
    }
    "be rejected without actions" in {
      new RandomAgentProgram[Percept, String](Nil, new scala.util.Random(2L)) must throwA[IllegalArgumentException]
    }
  }

  "The decision-theoretic agent program" should {
    def program(actions: List[String]): DTAgentProgram[String, String, String] =
      new DTAgentProgram[String, String, String](
        actions,
        (s: String, _: String) => Map(s -> 1.0),
        (_: String, _: String) => 1.0,
        (_: String) => 1.0
      )
    "always choose its only action" in {
      val p = program(List("wait"))
      p.agentFunction("percept", p.initialState(Map("s" -> 1.0)))._1 must_== "wait"
    }
    "choose the first of two actions of the same expected utility" in {
      val p = program(List("left", "right"))
      p.agentFunction("percept", p.initialState(Map("s" -> 1.0)))._1 must_== "left"
    }
  }

  // an environment that is a counter: the sensor reads it and the actuator adds the action to it
  val reader: Sensor[Int, Int]     = new Sensor[Int, Int] { def perceive(e: Int): Option[Int] = Some(e) }
  val adder: Actuator[Int, Int]    = new Actuator[Int, Int] { def act(action: Int, e: Int): Int = e + action }
  val incrementer: AgentProgram[Int, Int] = new AgentProgram[Int, Int] { val agentFunction: AgentFunction = _ => 1 }

  def counterAgent(s: List[Sensor[Int, Int]], a: List[Actuator[Int, Int]]): Agent[Int, Int, Int] = new Agent[Int, Int, Int] {
    val sensors: List[Sensor[Int, Int]]     = s
    val actuators: List[Actuator[Int, Int]] = a
    val agentProgram: AgentProgram[Int, Int] = incrementer
  }

  "The environment simulator" should {
    "leave the environment as it is, with no time steps, when run for 0 steps" in {
      val history = EnvironmentSimulator.simulate(counterAgent(List(reader), List(adder)), 5, 0)
      (history.steps must beEmpty) and (history.states must_== List(5))
    }
    "leave the environment as it is when the agent perceives nothing" in {
      val history = EnvironmentSimulator.simulate(counterAgent(Nil, List(adder)), 5, 3)
      (history.states must_== List(5, 5, 5, 5)) and (history.steps.map(_.summary.actions) must_== List.fill(3)(Nil))
    }
    "leave the environment as it is when the agent has no actuators, and change it otherwise" in {
      (EnvironmentSimulator.simulate(counterAgent(List(reader), Nil), 5, 2).states must_== List(5, 5, 5)) and
        (EnvironmentSimulator.simulate(counterAgent(List(reader), List(adder)), 5, 2).states must_== List(5, 6, 7))
    }
    "reject an empty list of environments, on which no average score is defined" in {
      val counted: PerformanceMeasure[Int, Int, Int] = new PerformanceMeasure[Int, Int, Int] {
        def apply(history: EnvironmentHistory[Int, Int, Int]): Double = history.states.last.toDouble
      }
      val factory                             = () => counterAgent(List(reader), List(adder))
      val atFive: Agent[Int, Int, Int] => Int = _ => 5
      (EnvironmentSimulator.testAgent(factory, Nil, 3, counted) must throwA[IllegalArgumentException]) and
        (EnvironmentSimulator.testAgent(factory, List(atFive), 3, counted) must_== 8.0)
    }
  }
}
