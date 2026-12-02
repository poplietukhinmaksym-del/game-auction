package auction

import auction.AuctionError._
import auction.LogEvent._

/** Стан системи: усі лоти. Результат згортання (fold) журналу подій. */
final case class AuctionHouse(lots: Map[String, Auction] = Map.empty) {

  /** Застосувати подію. Заборонена за станом операція = Left, стан не змінюється. */
  def handle(event: LogEvent): Either[AuctionError, AuctionHouse] = event match {
    case ListedLot(id, start, step, buyout) =>
      if (lots.contains(id.value)) Left(LotAlreadyExists(id.value))
      else Auction.list(id.value, start, step, buyout).map(a => copy(lots = lots.updated(id.value, a)))

    case BidMade(id, player, amount) =>
      update(id)(_.placeBid(player.value, amount))

    case RefundIssued(id, player, amount) =>
      update(id)(_.acknowledgeRefund(player.value, amount))

    case BoughtOutLot(id, player, price) =>
      update(id) { a =>
        a.buyoutPrice match {
          case Some(expected) if a.isOpen && expected != price => Left(BuyoutPriceMismatch(price, expected))
          case _                                               => a.buyOut(player.value)
        }
      }
  }

  private def update(id: LotId)(f: Auction => Either[AuctionError, Auction]): Either[AuctionError, AuctionHouse] =
    lots.get(id.value)
      .toRight[AuctionError](UnknownLot(id.value))
      .flatMap(f)
      .map(a => copy(lots = lots.updated(id.value, a)))

  // ---------- Аналітика ----------

  def lotCount: Int                  = lots.size
  def openLots: Int                  = lots.values.count(_.isOpen)
  def closedLots: Int                = lots.values.count(!_.isOpen)
  def totalBids: Long                = lots.values.map(_.totalBids.toLong).sum
  def totalRefunded: Long            = lots.values.map(_.totalRefunded).sum
  def totalBuyoutVolume: Long        = lots.values.flatMap(_.buyoutWinner).map(_.price).sum
  def goldHeldInEscrow: Long         = lots.values.filter(_.isOpen).flatMap(_.highestBid).map(_.amount).sum

  /** Топ-n лотів за поточною ціною (серед відкритих із ставками). */
  def topLotsByPrice(n: Int): Vector[(String, Long)] =
    lots.toVector.filter { case (_, a) => a.isOpen && a.totalBids > 0 }
      .map { case (id, a) => (id, a.currentPrice) }
      .sortBy { case (id, price) => (-price, id) }.take(n)

  /** Топ-n лотів за кількістю ставок. */
  def topLotsByBids(n: Int): Vector[(String, Int)] =
    lots.toVector.map { case (id, a) => (id, a.totalBids) }
      .sortBy { case (id, c) => (-c, id) }.take(n)

  /** Топ-n гравців за кількістю прийнятих ставок. */
  def topBidders(n: Int): Vector[(String, Int)] =
    lots.values.iterator.flatMap(_.bids.iterator.map(_.player)).toVector
      .groupBy(identity).toVector.map { case (p, xs) => (p, xs.size) }
      .sortBy { case (p, c) => (-c, p) }.take(n)

  /** Інваріанти всієї системи (збереження золота, крок ставок, підтвердження повернень). */
  def invariantViolations: Vector[String] =
    lots.toVector.sortBy(_._1).flatMap { case (_, a) => a.invariantViolations }
}

object AuctionHouse {
  val empty: AuctionHouse = AuctionHouse()
}
