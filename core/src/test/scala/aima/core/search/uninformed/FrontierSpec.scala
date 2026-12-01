package aima.core.search.uninformed

import aima.core.search.{CostNode, Frontier, StateNode}
import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class FrontierSpec extends Specification {

  type SNode = StateNode[String, Int]
  type CNode = CostNode[String, Int]

  def stateNode(s: String): SNode        = StateNode(s, 0, None)
  def costNode(s: String, c: Int): CNode  = CostNode(s, c, 0, None)

  def drain(frontier: Frontier[String, Int, SNode]): List[String] =
    frontier.removeLeaf match {
      case None               => Nil
      case Some((leaf, rest)) => leaf.state :: drain(rest)
    }

  def drainCost(frontier: Frontier[String, Int, CNode]): List[(String, Int)] =
    frontier.removeLeaf match {
      case None               => Nil
      case Some((leaf, rest)) => (leaf.state, leaf.cost) :: drainCost(rest)
    }

  // the cheapest node first: PriorityQueue dequeues the largest element, so the order on the costs is reversed
  val cheapestFirst: Ordering[CNode] = Ordering.by[CNode, Int](_.cost).reverse

  "the FIFO queue must remove the nodes in the order they were added, and know their states" in {
    val frontier = new FIFOQueueFrontier[String, Int, SNode](stateNode("A"))
      .addAll(List(stateNode("B"), stateNode("C")))
      .add(stateNode("D"))
    (drain(frontier) must_== List("A", "B", "C", "D")) and
      (frontier.contains("C") must beTrue) and
      (frontier.contains("E") must beFalse) and
      (frontier.getNode("B").map(_.state) must_== Some("B"))
  }

  "removing a leaf from the FIFO queue must leave the other nodes" in {
    val frontier = new FIFOQueueFrontier[String, Int, SNode](stateNode("A")).add(stateNode("B"))
    frontier.removeLeaf.map { case (leaf, rest) => (leaf.state, rest.contains("A"), rest.contains("B")) } must_==
      Some(("A", false, true))
  }

  "the priority queue must remove the cheapest node first, and replace a node by a cheaper one of the same state" in {
    val frontier = new PriorityQueueHashSetFrontier[String, Int, CNode](costNode("A", 5), cheapestFirst)
      .addAll(List(costNode("B", 1), costNode("C", 3)))
      .replaceByState(costNode("A", 2))
    (frontier.getNode("A").map(_.cost) must_== Some(2)) and
      (drainCost(frontier) must_== List(("B", 1), ("A", 2), ("C", 3))) and
      (frontier.contains("A") must beFalse)
  }
}
