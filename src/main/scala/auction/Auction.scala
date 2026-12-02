package auction

import auction.AuctionError._
import auction.AuctionEvent._

/**
 * Незмінний (immutable) стан аукціону одного лота.
 * Кожна операція повертає або помилку, або новий стан; відхилена операція стан не змінює.
 */
final case class Auction private (
    item: String,
    startingPrice: Long,
    minStep: Long,
    buyoutPrice: Option[Long],
    bids: Vector[Bid],               // лише прийняті ставки; кожна наступна строго більша за попередню
    refunds: Vector[BidRefunded],
    pendingRefunds: Vector[BidRefunded], // повернення, створені системою, але ще не підтверджені в журналі
    buyout: Option[BoughtOut],
    events: Vector[AuctionEvent]
) {

  // ---------- Аналітика ----------

  /** Поточна максимальна ставка (None, якщо ставок ще не було). */
  def highestBid: Option[Bid] = bids.lastOption

  /** Лідер аукціону. */
  def leader: Option[String] = highestBid.map(_.player)

  /** Загальна кількість прийнятих ставок. */
  def totalBids: Int = bids.size

  /** Поточна ціна: максимальна ставка або стартова ціна, якщо ставок немає. */
  def currentPrice: Long = highestBid.fold(startingPrice)(_.amount)

  /** Різниця між поточною ставкою та початковою ціною. */
  def priceDifference: Long = currentPrice - startingPrice

  /** Мінімально допустима наступна ставка. Перша ставка може дорівнювати стартовій ціні. */
  def minimumNextBid: Long = highestBid.fold(startingPrice)(_.amount + minStep)

  def isOpen: Boolean = buyout.isEmpty

  /** Переможець за викупом (якщо був). */
  def buyoutWinner: Option[BoughtOut] = buyout

  /** Загальна сума золота, повернена гравцям. */
  def totalRefunded: Long = refunds.map(_.amount).sum

  /** Інваріанти лота. Порожній результат = усе гаразд. */
  def invariantViolations: Vector[String] = {
    val held = if (isOpen) highestBid.fold(0L)(_.amount) else 0L
    val conservation =
      if (bids.map(_.amount).sum != totalRefunded + held)
        Vector(s"[$item] gold not conserved: bids=${bids.map(_.amount).sum}, refunded=$totalRefunded, held=$held")
      else Vector.empty
    val firstOk = bids.headOption.forall(_.amount >= startingPrice)
    val stepsOk = bids.zip(bids.drop(1)).forall { case (a, b) => b.amount - a.amount >= minStep }
    val monotonic =
      if (firstOk && stepsOk) Vector.empty
      else Vector(s"[$item] min step or starting price violated")
    val pending =
      if (pendingRefunds.isEmpty) Vector.empty
      else Vector(s"[$item] unconfirmed refunds: ${pendingRefunds.size}")
    conservation ++ monotonic ++ pending
  }

  // ---------- Події ----------

  /** Підтвердження повернення золота з журналу: має відповідати поверненню, яке система створила сама. */
  def acknowledgeRefund(player: String, amount: Long): Either[AuctionError, Auction] = {
    val idx = pendingRefunds.indexOf(BidRefunded(player, amount))
    if (idx < 0) Left(UnexpectedRefund(player, amount))
    else Right(copy(pendingRefunds = pendingRefunds.patch(idx, Nil, 1)))
  }

  /** Нова ставка. Якщо попередній лідер є — йому автоматично повертається золото. */
  def placeBid(player: String, amount: Long): Either[AuctionError, Auction] =
    if (!isOpen) Left(AuctionClosed)
    else if (amount <= 0) Left(InvalidAmount)
    else if (leader.contains(player)) Left(AlreadyLeading(player))
    else if (buyoutPrice.exists(amount >= _)) Left(BidReachesBuyout(amount, buyoutPrice.get))
    else if (amount < minimumNextBid) Left(BidTooLow(amount, minimumNextBid))
    else {
      val bid    = Bid(player, amount)
      val refund = highestBid.map(p => BidRefunded(p.player, p.amount)).toVector
      Right(
        copy(
          bids = bids :+ bid,
          refunds = refunds ++ refund,
          pendingRefunds = pendingRefunds ++ refund,
          events = events ++ (Vector[AuctionEvent](BidPlaced(bid)) ++ refund)
        )
      )
    }

  /** Достроковий викуп за фіксованою ціною; золото поточного лідера повертається. Аукціон закривається. */
  def buyOut(player: String): Either[AuctionError, Auction] =
    if (!isOpen) Left(AuctionClosed)
    else
      buyoutPrice match {
        case None => Left(NoBuyoutAvailable)
        case Some(price) =>
          val refund = highestBid.map(p => BidRefunded(p.player, p.amount)).toVector
          val sold   = BoughtOut(player, price)
          Right(
            copy(
              refunds = refunds ++ refund,
              pendingRefunds = pendingRefunds ++ refund,
              buyout = Some(sold),
              events = events ++ (refund ++ Vector[AuctionEvent](sold))
            )
          )
      }
}

object Auction {

  /** Виставлення лота. */
  def list(
      item: String,
      startingPrice: Long,
      minStep: Long,
      buyoutPrice: Option[Long] = None
  ): Either[AuctionError, Auction] =
    if (item.trim.isEmpty) Left(InvalidListing("Назва предмета порожня"))
    else if (startingPrice <= 0) Left(InvalidListing("Початкова ціна має бути додатною"))
    else if (minStep <= 0) Left(InvalidListing("Мінімальний крок має бути додатним"))
    else if (buyoutPrice.exists(_ <= startingPrice))
      Left(InvalidListing("Ціна викупу має бути більшою за початкову"))
    else
      Right(
        Auction(
          item, startingPrice, minStep, buyoutPrice,
          bids = Vector.empty,
          refunds = Vector.empty,
          pendingRefunds = Vector.empty,
          buyout = None,
          events = Vector(LotListed(item, startingPrice, minStep, buyoutPrice))
        )
      )
}
