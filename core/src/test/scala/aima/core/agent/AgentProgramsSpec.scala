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
    "do nothing on a sequence missing from the table" in {
      val program = tableDriven
      program.agentFunction(("B", "Clean"))
      program.agentFunction(("B", "Clean")) must_== "NoOp"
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
    "keep moving while a square is not known to be clean" in {
      val program = modelBased
      List(("B", "Clean"), ("A", "Dirty"), ("A", "Clean")).map(program.agentFunction) must_==
        List("Left", "Suck", "NoOp")
    }
  }
}
