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

  "a frontier of a single node must give it and be left empty" in {
    val fifo     = new FIFOQueueFrontier[String, Int, SNode](stateNode("A"))
    val lifo     = new LIFOStackFrontier[String, Int, SNode](stateNode("A"))
    val priority = new PriorityQueueHashSetFrontier[String, Int, CNode](costNode("A", 1), cheapestFirst)
    (drain(fifo) must_== List("A")) and (drain(lifo) must_== List("A")) and
      (drainCost(priority) must_== List(("A", 1))) and (priority.removeLeaf must beNone)
  }

  "the FIFO queue and the LIFO stack must keep the order of nodes of the same state" in {
    val twins = List(StateNode("A", 1, None), StateNode("A", 2, None))
    val fifo  = new FIFOQueueFrontier[String, Int, SNode](stateNode("S")).addAll(twins)
    val lifo  = new LIFOStackFrontier[String, Int, SNode](stateNode("S")).addAll(twins)
    def actions(frontier: Frontier[String, Int, SNode]): List[Int] = frontier.removeLeaf match {
      case None               => Nil
      case Some((leaf, rest)) => leaf.action :: actions(rest)
    }
    (actions(fifo) must_== List(0, 1, 2)) and (actions(lifo) must_== List(2, 1, 0))
  }

  "the priority queue must give the nodes of the same cost before the more expensive ones" in {
    val frontier = new PriorityQueueHashSetFrontier[String, Int, CNode](costNode("A", 1), cheapestFirst)
      .addAll(List(costNode("C", 2), costNode("B", 1)))
    val drained = drainCost(frontier)
    (drained.map(_._2) must_== List(1, 1, 2)) and (drained.take(2).map(_._1).toSet must_== Set("A", "B"))
  }
}
