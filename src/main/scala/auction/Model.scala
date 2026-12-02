package auction

/** Ставка гравця (сума в золоті). */
final case class Bid(player: String, amount: Long)

/** Події, що відбулися на аукціоні (журнал подій). */
sealed trait AuctionEvent
object AuctionEvent {
  /** 1. Виставлення лота з початковою ціною. */
  final case class LotListed(
      item: String,
      startingPrice: Long,
      minStep: Long,
      buyoutPrice: Option[Long]
  ) extends AuctionEvent

  /** 2. Нова ставка гравця. */
  final case class BidPlaced(bid: Bid) extends AuctionEvent

  /** 3. Повернення золота гравцеві, чию ставку перебили. */
  final case class BidRefunded(player: String, amount: Long) extends AuctionEvent

  /** 4. Достроковий викуп за фіксованою ціною. */
  final case class BoughtOut(player: String, price: Long) extends AuctionEvent
}

/** Причини відхилення операції. */
sealed trait AuctionError
object AuctionError {
  final case class InvalidListing(reason: String) extends AuctionError
  case object InvalidAmount extends AuctionError
  case object AuctionClosed extends AuctionError
  /** Ставка не перевищує поточну щонайменше на мінімальний крок. */
  final case class BidTooLow(offered: Long, minimumRequired: Long) extends AuctionError
  /** Лідер не може перебивати власну ставку. */
  final case class AlreadyLeading(player: String) extends AuctionError
  /** Ставка >= ціни викупу: для цього є окрема операція buyout. */
  final case class BidReachesBuyout(offered: Long, buyoutPrice: Long) extends AuctionError
  case object NoBuyoutAvailable extends AuctionError
  /** Лот з таким id не існує. */
  final case class UnknownLot(lotId: String) extends AuctionError
  final case class LotAlreadyExists(lotId: String) extends AuctionError
  /** У журналі є повернення золота, якого система не очікувала. */
  final case class UnexpectedRefund(player: String, amount: Long) extends AuctionError
  /** Ціна викупу в журналі не збігається з ціною лота. */
  final case class BuyoutPriceMismatch(logged: Long, expected: Long) extends AuctionError
}
