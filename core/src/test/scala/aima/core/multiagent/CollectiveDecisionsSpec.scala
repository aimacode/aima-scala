package aima.core.multiagent

import org.specs2.mutable.Specification

/**
 * @author Donato Meoli
 */
class CollectiveDecisionsSpec extends Specification {

  // the glove market: players 1 and 2 hold a left glove, player 3 a right glove, and a coalition is worth the number
  // of pairs it can make
  def gloves(coalition: Set[Int]): Double =
    math.min(coalition.count(Set(1, 2)), coalition.count(Set(3))).toDouble

  val players: List[Int] = List(1, 2, 3)

  "The Shapley value of the glove market" should {
    val phi = CooperativeGames.shapleyValue(players, gloves)

    "give 2/3 to the scarce right glove and 1/6 to each left glove" in {
      (phi(1) must beCloseTo(1.0 / 6.0, 1e-9)) and (phi(2) must beCloseTo(1.0 / 6.0, 1e-9)) and
        (phi(3) must beCloseTo(2.0 / 3.0, 1e-9))
    }
    "distribute the whole value of the grand coalition" in {
      phi.values.sum must beCloseTo(gloves(players.toSet), 1e-9)
    }
  }

  "The core of the glove market" should {
    "contain the payoff giving everything to player 3" in {
      CooperativeGames.isInCore(players, gloves, Map(1 -> 0.0, 2 -> 0.0, 3 -> 1.0)) must beTrue
    }
    "not contain a split between players 1 and 3, to which {2, 3} objects" in {
      CooperativeGames.isInCore(players, gloves, Map(1 -> 0.5, 2 -> 0.0, 3 -> 0.5)) must beFalse
    }
    "not contain a payoff that does not distribute v(N)" in {
      CooperativeGames.isInCore(players, gloves, Map(1 -> 0.0, 2 -> 0.0, 3 -> 2.0)) must beFalse
    }
  }

  "A point of the core" should {
    "be the single point of the glove market, which gives everything to player 3" in {
      CooperativeGames.corePoint(players, gloves) must beLike {
        case Some(x) =>
          (players.forall(i => math.abs(x(i) - Map(1 -> 0.0, 2 -> 0.0, 3 -> 1.0)(i)) < 1e-9) must beTrue) and
            (CooperativeGames.isInCore(players, gloves, x) must beTrue)
      }
    }
    "not exist in the three-player majority game, where some pair always gets less than 1" in {
      def majority(coalition: Set[Int]): Double = if (coalition.size >= 2) 1.0 else 0.0
      (CooperativeGames.corePoint(players, majority) must beNone) and
        (CooperativeGames.isCoreEmpty(players, majority) must beTrue) and
        (CooperativeGames.isCoreEmpty(players, gloves) must beFalse)
    }
    "be in the large core of a superadditive game" in {
      val square = (coalition: Set[Char]) => coalition.size.toDouble * coalition.size
      CooperativeGames.corePoint(List('a', 'b', 'c'), square) must beLike {
        case Some(x) => CooperativeGames.isInCore(List('a', 'b', 'c'), square, x) must beTrue
      }
    }
  }

  // Condorcet's paradox, where the majority preferences are cyclic, and an election where the three rules disagree
  val condorcetParadox: List[List[String]] = List(List("a", "b", "c"), List("c", "a", "b"), List("b", "c", "a"))
  val election: List[List[String]] =
    List.fill(4)(List("a", "b", "c")) ++ List.fill(3)(List("b", "c", "a")) ++ List.fill(2)(List("c", "b", "a"))

  "The voting rules" should {
    "elect a by plurality, with 4 first places" in {
      SocialChoice.pluralityWinner(election) must beSome("a")
    }
    "elect the compromise candidate b by the Borda count" in {
      SocialChoice.bordaWinner(election) must beSome("b")
    }
    "make b the Condorcet winner, who beats a and c" in {
      SocialChoice.condorcetWinner(election) must beSome("b")
    }
    "find no Condorcet winner in Condorcet's paradox" in {
      SocialChoice.condorcetWinner(condorcetParadox) must beNone
    }
  }

  "The Vickrey auction" should {
    "let the highest bidder win at the second highest bid" in {
      Mechanisms.vickreyAuction(List("a" -> 10.0, "b" -> 8.0, "c" -> 5.0)) must beSome(("a", 8.0))
    }
    "let a single bidder pay the reserve price, 0 by default" in {
      Mechanisms.vickreyAuction(List("a" -> 10.0)) must beSome(("a", 0.0))
      Mechanisms.vickreyAuction(List("a" -> 10.0), reserve = 5.0) must beSome(("a", 5.0))
    }
    "not take a bid below the reserve price" in {
      Mechanisms.vickreyAuction(List("a" -> 4.0), reserve = 5.0) must beNone
    }
    "let the winner pay the reserve price when the second highest bid is below it" in {
      Mechanisms.vickreyAuction(List("a" -> 10.0, "b" -> 3.0), reserve = 5.0) must beSome(("a", 5.0))
      Mechanisms.vickreyAuction(List("a" -> 10.0, "b" -> 8.0), reserve = 5.0) must beSome(("a", 8.0))
    }
  }

  "The contract net protocol" should {
    val costs: Map[(String, String), Double] =
      Map(("painter", "paint") -> 10.0, ("cheap painter", "paint") -> 7.0, ("electrician", "wire") -> 5.0)
    val agents = List("painter", "cheap painter", "electrician")

    "award each task to the capable agent with the lowest cost" in {
      Mechanisms.contractNet(List("paint", "wire"), agents, (a: String, t: String) => costs.get((a, t))) must_==
        Map("paint" -> Some(("cheap painter", 7.0)), "wire" -> Some(("electrician", 5.0)))
    }
    "award each task to the highest bid with the reverse ordering" in {
      Mechanisms.contractNet(
        List("paint"),
        agents,
        (a: String, t: String) => costs.get((a, t)),
        Ordering.Double.TotalOrdering.reverse
      ) must_== Map("paint" -> Some(("painter", 10.0)))
    }
    "leave unallocated a task that nobody can do" in {
      Mechanisms.contractNet(List("fly"), List("painter"), (_: String, _: String) => Option.empty[Double]) must_==
        Map("fly" -> None)
    }
  }

  "The alternating offers bargaining" should {
    "give 1 / (1 + gamma) to the first mover with equal discount factors" in {
      val (a, b) = Mechanisms.alternatingOffersBargaining(0.5, 0.5)
      (a must beCloseTo(1.0 / 1.5, 1e-9)) and (b must beCloseTo(0.5 / 1.5, 1e-9))
    }
    "give everything to the first mover when the responder is totally impatient" in {
      val (a, b) = Mechanisms.alternatingOffersBargaining(0.0, 0.0)
      (a must beCloseTo(1.0, 1e-9)) and (b must beCloseTo(0.0, 1e-9))
    }
    "give the larger share to the more patient agent" in {
      val (a, b) = Mechanisms.alternatingOffersBargaining(0.9, 0.5)
      (a must beGreaterThan(b)) and (a + b must beCloseTo(1.0, 1e-9))
    }
  }

  "the edge cases of collective decisions" should {
    def majority(coalition: Set[Int]): Double = if (coalition.size >= 2) 1.0 else 0.0
    val noBallots = List.empty[List[String]]

    "give a single player the value of the grand coalition, which is the only payoff in the core" in {
      val v = (coalition: Set[Int]) => if (coalition.isEmpty) 0.0 else 5.0
      CooperativeGames.shapleyValue(List(1), v) must_== Map(1 -> 5.0)
      CooperativeGames.isInCore(List(1), v, Map(1 -> 5.0)) must beTrue
      CooperativeGames.isInCore(List(1), v, Map(1 -> 4.0)) must beFalse
    }
    "give every player 0 in a game where every coalition is worth 0" in {
      CooperativeGames.shapleyValue(players, (_: Set[Int]) => 0.0).values.forall(_ == 0.0) must beTrue
    }
    "find no payoff in the empty core of the three-player majority game" in {
      List(
        Map(1 -> 1.0 / 3.0, 2 -> 1.0 / 3.0, 3 -> 1.0 / 3.0),
        Map(1 -> 1.0, 2 -> 0.0, 3 -> 0.0),
        Map(1 -> 0.5, 2 -> 0.5, 3 -> 0.0)
      ).exists(payoff => CooperativeGames.isInCore(players, majority, payoff)) must beFalse
    }
    "award nothing without tasks, and leave a task unallocated without agents" in {
      val bid = (_: String, _: String) => Option(1.0)
      Mechanisms.contractNet(List.empty[String], List("painter"), bid) must beEmpty
      Mechanisms.contractNet(List("paint"), List.empty[String], bid) must_== Map("paint" -> None)
    }
    "award a task to the first of two agents with the same bid" in {
      Mechanisms.contractNet(List("paint"), List("first", "second"), (_: String, _: String) => Option(3.0)) must_==
        Map("paint" -> Some(("first", 3.0)))
    }
    "let the first of two highest bidders win at their common bid" in {
      Mechanisms.vickreyAuction(List("a" -> 10.0, "b" -> 10.0, "c" -> 5.0)) must beSome(("a", 10.0))
    }
    "make no sale without bids" in {
      Mechanisms.vickreyAuction(List.empty[(String, Double)]) must beNone
    }
    "elect the first choice of a single ballot by every rule" in {
      val one = List(List("a", "b", "c"))
      SocialChoice.pluralityWinner(one) must beSome("a")
      SocialChoice.bordaWinner(one) must beSome("a")
      SocialChoice.condorcetWinner(one) must beSome("a")
    }
    "break a tie in favour of the candidate that appears first, and find no Condorcet winner" in {
      val tied = List(List("a", "b"), List("b", "a"))
      SocialChoice.pluralityWinner(tied) must beSome("a")
      SocialChoice.bordaWinner(tied) must beSome("a")
      SocialChoice.condorcetWinner(tied) must beNone
    }
    "elect nobody without ballots" in {
      SocialChoice.pluralityWinner(noBallots) must beNone
      SocialChoice.bordaWinner(noBallots) must beNone
      SocialChoice.condorcetWinner(noBallots) must beNone
    }
  }
}
