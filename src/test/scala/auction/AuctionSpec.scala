package auction

import auction.AuctionError._
import auction.AuctionEvent._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AuctionSpec extends AnyFlatSpec with Matchers {

  private def ok[A](e: Either[AuctionError, A]): A =
    e.fold(err => fail(s"Неочікувана помилка: $err"), identity)

  private def newLot() =
    ok(Auction.list("Меч Безодні", startingPrice = 100, minStep = 10, buyoutPrice = Some(500)))

  "Щойно виставлений лот" should "не мати ставок і лідера, ціна дорівнює стартовій" in {
    val a = newLot()
    a.highestBid shouldBe None
    a.leader shouldBe None
    a.totalBids shouldBe 0
    a.currentPrice shouldBe 100
    a.priceDifference shouldBe 0
    a.minimumNextBid shouldBe 100
    a.events shouldBe Vector(LotListed("Меч Безодні", 100, 10, Some(500)))
  }

  "Типовий сценарій торгів" should "визначати лідера, кількість ставок, різницю цін і повертати золото" in {
    val a = for {
      a1 <- newLot().placeBid("Alice", 100)
      a2 <- a1.placeBid("Bob", 120)
      a3 <- a2.placeBid("Carol", 130)
    } yield a3
    val result = ok(a)

    result.highestBid shouldBe Some(Bid("Carol", 130))
    result.leader shouldBe Some("Carol")
    result.totalBids shouldBe 3
    result.priceDifference shouldBe 30
    result.minimumNextBid shouldBe 140
    result.refunds shouldBe Vector(BidRefunded("Alice", 100), BidRefunded("Bob", 120))
    result.totalRefunded shouldBe 220
    result.events shouldBe Vector(
      LotListed("Меч Безодні", 100, 10, Some(500)),
      BidPlaced(Bid("Alice", 100)),
      BidPlaced(Bid("Bob", 120)),
      BidRefunded("Alice", 100),
      BidPlaced(Bid("Carol", 130)),
      BidRefunded("Bob", 120)
    )
  }

  "Ставка" should "відхилятися, якщо не перевищує поточну на мінімальний крок" in {
    val a = ok(newLot().placeBid("Alice", 100))
    a.placeBid("Bob", 105) shouldBe Left(BidTooLow(105, 110))
    a.placeBid("Bob", 100) shouldBe Left(BidTooLow(100, 110))
    ok(a.placeBid("Bob", 110)).leader shouldBe Some("Bob") // рівно поточна + крок — прийнято
  }

  it should "відхилятися, якщо нижча за стартову ціну (перша ставка)" in {
    newLot().placeBid("Alice", 90) shouldBe Left(BidTooLow(90, 100))
  }

  it should "не змінювати стан і не рахуватися при відхиленні" in {
    val a = ok(newLot().placeBid("Alice", 100))
    a.placeBid("Bob", 101).isLeft shouldBe true
    a.totalBids shouldBe 1
    a.refunds shouldBe empty
    a.leader shouldBe Some("Alice")
  }

  it should "відхилятися, якщо лідер перебиває сам себе, або сума некоректна" in {
    val a = ok(newLot().placeBid("Alice", 100))
    a.placeBid("Alice", 200) shouldBe Left(AlreadyLeading("Alice"))
    newLot().placeBid("Bob", 0) shouldBe Left(InvalidAmount)
    newLot().placeBid("Bob", -5) shouldBe Left(InvalidAmount)
  }

  it should "відхилятися, якщо досягає ціни викупу" in {
    newLot().placeBid("Bob", 500) shouldBe Left(BidReachesBuyout(500, 500))
  }

  "Достроковий викуп" should "закрити аукціон, повернути золото лідеру і заборонити нові ставки" in {
    val a      = ok(newLot().placeBid("Alice", 100).flatMap(_.placeBid("Bob", 150)))
    val bought = ok(a.buyOut("Carol"))

    bought.isOpen shouldBe false
    bought.buyoutWinner shouldBe Some(BoughtOut("Carol", 500))
    bought.refunds.last shouldBe BidRefunded("Bob", 150)
    bought.totalRefunded shouldBe 250
    bought.events.takeRight(2) shouldBe Vector(BidRefunded("Bob", 150), BoughtOut("Carol", 500))
    bought.placeBid("Dave", 1000) shouldBe Left(AuctionClosed)
    bought.buyOut("Dave") shouldBe Left(AuctionClosed)
  }

  it should "бути недоступним для лота без ціни викупу" in {
    val a = ok(Auction.list("Щит", 50, 5))
    a.buyOut("Bob") shouldBe Left(NoBuyoutAvailable)
  }

  "Виставлення лота" should "відхиляти некоректні параметри" in {
    Auction.list("", 100, 10).isLeft shouldBe true
    Auction.list("Меч", 0, 10).isLeft shouldBe true
    Auction.list("Меч", 100, 0).isLeft shouldBe true
    Auction.list("Меч", 100, 10, Some(100)).isLeft shouldBe true
  }
}
