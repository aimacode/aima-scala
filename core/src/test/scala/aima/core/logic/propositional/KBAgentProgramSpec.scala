package aima.core.logic.propositional

import org.specs2.mutable.Specification

import scala.annotation.tailrec

/**
  * A traffic-light agent: it perceives whether the light is red, and its KB says to stop at red and to go otherwise,
  * for the first three time steps.
  */
object TrafficLight {
  sealed trait Move
  case object Stop extends Move
  case object Go   extends Move

  def red(t: Int): Symbol              = Symbol(s"Red_$t")
  def best(m: Move, t: Int): Symbol    = Symbol(s"Best${m}_$t")
  def did(m: Move, t: Int): Symbol     = Symbol(s"Did${m}_$t")

  val rules: PropKB = PropKB((0 to 2).toList.flatMap { t =>
    List[Sentence](Implies(red(t), best(Stop, t)), Implies(Not(red(t)), best(Go, t)))
  }: _*)

  val program: KBAgentProgram[Boolean, Move] = new KBAgentProgram[Boolean, Move] {
    def actions: List[Move]                                    = List(Stop, Go)
    def noAction: Move                                         = Stop
    def makePerceptSentence(isRed: Boolean, t: Int): Sentence = if (isRed) red(t) else Not(red(t))
    def makeActionQuery(m: Move, t: Int): Sentence             = best(m, t)
    def makeActionSentence(m: Move, t: Int): Sentence          = did(m, t)
  }

  def run(percepts: List[Boolean]): (List[Move], KBAgentState) = {
    @tailrec def loop(ps: List[Boolean], state: KBAgentState, moves: List[Move]): (List[Move], KBAgentState) =
      ps match {
        case Nil => (moves.reverse, state)
        case p :: rest =>
          val (m, next) = program.agentFunction(p, state)
          loop(rest, next, m :: moves)
      }
    loop(percepts, program.initialState(rules), Nil)
  }
}

/**
  * @author Donato Meoli
  */
class KBAgentProgramSpec extends Specification {
  import TrafficLight._

  "KB-AGENT" should {
    "ask its KB for the action entailed by each percept" in {
      run(List(true, false, true))._1 must_== List(Stop, Go, Stop)
    }
    "count the time and tell its KB the actions it took" in {
      val (_, state) = run(List(false, true))
      state.t must_== 2
      List(state.kb.ask(did(Go, 0)), state.kb.ask(did(Stop, 1)), state.kb.ask(did(Stop, 0))) must_==
        List(true, true, false)
    }
    "fall back to noAction when the KB entails no action query" in {
      run(List(true, true, true, false))._1 must_== List(Stop, Stop, Stop, Stop)
    }
  }
}
