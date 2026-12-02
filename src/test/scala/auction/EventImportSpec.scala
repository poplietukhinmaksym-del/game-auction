package auction

import auction.AuctionError._
import auction.AuctionEvent.BoughtOut
import auction.LogEvent._
import auction.ParseError._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.io.{Codec, Source}
import scala.util.Using

class EventImportSpec extends AnyFlatSpec with Matchers {

  private def id(s: String)     = LotId.from(s).fold(e => fail(s"$e"), identity)
  private def player(s: String) = PlayerName.from(s).fold(e => fail(s"$e"), identity)
  private def run(lines: String*): ImportReport = EventImporter.importLines(lines.iterator)
  private def failedField(line: String): Option[String] =
    EventParser.parseLine(line).left.toOption.collect { case InvalidField(f, _, _) => f }
  private def kind(x: Any): String = x.getClass.getSimpleName.stripSuffix("$")

  // ---------- Парсер: рядок -> Either ----------

  "Парсер" should "перетворювати валідні рядки на типізовані події" in {
    EventParser.parseLine("LOT_LISTED,L1,100,10,500") shouldBe Right(ListedLot(id("L1"), 100, 10, Some(500)))
    EventParser.parseLine("LOT_LISTED,L1,100,10,") shouldBe Right(ListedLot(id("L1"), 100, 10, None))
    EventParser.parseLine("BID,L1,alice,120,") shouldBe Right(BidMade(id("L1"), player("alice"), 120))
    EventParser.parseLine("REFUND,L1,alice,100,") shouldBe Right(RefundIssued(id("L1"), player("alice"), 100))
    EventParser.parseLine("BUYOUT,L1,dave,500,") shouldBe Right(BoughtOutLot(id("L1"), player("dave"), 500))
  }

  it should "доповнювати рядок до 5 колонок, якщо кінцеві порожні колонки відсутні" in {
    EventParser.parseLine("BID,L1,alice,120") shouldBe Right(BidMade(id("L1"), player("alice"), 120))
  }

  it should "повертати Left (без винятків) для зіпсованих рядків" in {
    EventParser.parseLine("BID,L1,alice,120,,extra") shouldBe Left(WrongColumnCount(6))
    EventParser.parseLine("SELL,L1,alice,120,") shouldBe Left(UnknownEvent("SELL"))
    EventParser.parseLine("") shouldBe Left(UnknownEvent(""))
    EventParser.parseLine("REFUND,L1,alice,100,xyz") shouldBe Left(UnexpectedField("p4", "xyz"))
    failedField("BID,L1,alice,abc,") shouldBe Some("amount")
    failedField("BID,L1,alice,12.5,") shouldBe Some("amount")
    failedField("BID,L1,alice,-50,") shouldBe Some("amount")
    failedField("BID,L1,alice,0,") shouldBe Some("amount")
    failedField("BID,L1,alice,,") shouldBe Some("amount")
    failedField("BID,L1,alice,99999999999999999999,") shouldBe Some("amount")
    failedField("BID,L1,,120,") shouldBe Some("player")
    failedField("BID,L 1!,alice,120,") shouldBe Some("lotId")
    failedField("LOT_LISTED,L1,100,0,") shouldBe Some("minStep")
  }

  // ---------- Сценарій: старт -> ставки -> повернення -> викуп ----------

  private val scenario = Vector(
    "event,p1,p2,p3,p4",            // заголовок пропускається
    "LOT_LISTED,L1,100,10,500",     // 2
    "BID,L1,alice,100,",            // 3
    "BID,L1,bob,105,",              // 4: крок замалий -> порушення правила
    "BID,L1,bob,120,",              // 5
    "REFUND,L1,alice,100,",         // 6
    "###broken###",                 // 7: помилка парсингу
    "BID,L1,carol,130,",            // 8
    "REFUND,L1,bob,120,"            // 9
  )

  "Імпорт типового сценарію" should "згорнути події у стан і порахувати показники" in {
    val r = run(scenario: _*)
    r.totalRecords shouldBe 8
    r.parseErrors.map(_.line) shouldBe Vector(7)
    r.ruleViolations.map(v => (v.line, v.error)) shouldBe Vector((4, BidTooLow(105, 110)))
    r.acceptedEvents shouldBe 6

    val lot = r.house.lots("L1")
    lot.leader shouldBe Some("carol")
    lot.highestBid shouldBe Some(Bid("carol", 130))
    lot.totalBids shouldBe 3
    lot.priceDifference shouldBe 30
    lot.totalRefunded shouldBe 220
    r.house.goldHeldInEscrow shouldBe 130
    r.house.invariantViolations shouldBe empty
  }

  it should "закрити лот після викупу, повернути золото лідеру і відхилити пізніші ставки" in {
    val r = run(scenario ++ Vector(
      "BUYOUT,L1,dave,500,",
      "REFUND,L1,carol,130,",
      "BID,L1,erin,900,"            // лот закритий
    ): _*)
    val lot = r.house.lots("L1")
    lot.isOpen shouldBe false
    lot.buyoutWinner shouldBe Some(BoughtOut("dave", 500))
    lot.leader shouldBe Some("carol")           // остання прийнята ставка залишається в історії
    r.house.closedLots shouldBe 1
    r.house.totalBuyoutVolume shouldBe 500
    r.house.goldHeldInEscrow shouldBe 0
    r.ruleViolations.map(_.error) shouldBe Vector(BidTooLow(105, 110), AuctionClosed)
    r.house.invariantViolations shouldBe empty
  }

  // ---------- Граничні випадки ----------

  "Заборонені операції" should "потрапляти у ruleViolations і не змінювати стан" in {
    val r = run(
      "LOT_LISTED,L1,100,10,500",
      "LOT_LISTED,L1,200,10,",        // дублікат id
      "LOT_LISTED,L2,100,10,",
      "BID,L9,alice,100,",            // невідомий лот
      "BID,L1,alice,100,",
      "BID,L1,alice,200,",            // лідер перебиває себе
      "BID,L1,bob,500,",              // ставка досягає ціни викупу
      "BUYOUT,L2,bob,300,",           // у лота немає ціни викупу
      "BUYOUT,L1,bob,400,",           // ціна не збігається
      "REFUND,L1,zed,77,"             // повернення, якого система не очікувала
    )
    r.parseErrors shouldBe empty
    r.ruleViolations.map(_.error) shouldBe Vector(
      LotAlreadyExists("L1"),
      UnknownLot("L9"),
      AlreadyLeading("alice"),
      BidReachesBuyout(500, 500),
      NoBuyoutAvailable,
      BuyoutPriceMismatch(400, 500),
      UnexpectedRefund("zed", 77)
    )
    r.house.lots("L1").totalBids shouldBe 1
    r.house.lots("L1").isOpen shouldBe true
    r.house.lots("L1").startingPrice shouldBe 100    // дублікат не перезаписав лот
  }

  "Інваріанти" should "виявляти непідтверджені повернення в журналі" in {
    val withoutRefund = run("LOT_LISTED,L1,100,10,", "BID,L1,alice,100,", "BID,L1,bob,120,")
    withoutRefund.house.invariantViolations.size shouldBe 1

    val complete = run("LOT_LISTED,L1,100,10,", "BID,L1,alice,100,", "BID,L1,bob,120,", "REFUND,L1,alice,100,")
    complete.house.invariantViolations shouldBe empty
  }

  // ---------- Реальний фрагмент журналу (згенерований скриптом) ----------

  "Фрагмент згенерованого CSV" should "імпортуватися з очікуваними кількостями помилок і станом" in {
    val r = Using.resource(Source.fromResource("auction_sample.csv")(Codec.UTF8))(s => EventImporter.importLines(s.getLines()))

    // значення збігаються з виводом генератора (expected: bad = 10, violations = 32, BID = 76, LOT_LISTED = 33, BUYOUT = 2)
    r.totalRecords shouldBe 200
    r.parseErrors.size shouldBe 10
    r.ruleViolations.size shouldBe 32
    r.acceptedEvents shouldBe 158

    r.ruleViolations.groupBy(v => kind(v.error)).map { case (k, v) => k -> v.size } shouldBe Map(
      "AlreadyLeading" -> 1, "AuctionClosed" -> 4, "BidReachesBuyout" -> 7, "BidTooLow" -> 6,
      "NoBuyoutAvailable" -> 5, "UnexpectedRefund" -> 4, "UnknownLot" -> 5
    )

    val h = r.house
    h.lotCount shouldBe 33
    h.closedLots shouldBe 2
    h.totalBids shouldBe 76
    h.totalBuyoutVolume shouldBe 3700
    h.totalRefunded shouldBe 22910
    h.goldHeldInEscrow shouldBe 14070
    h.topLotsByPrice(1) shouldBe Vector(("L000017", 1100L))
    h.invariantViolations shouldBe empty
  }
}
