package auction

/** Помилки розбору рядка журналу (не винятки, а значення). */
sealed trait ParseError
object ParseError {
  final case class WrongColumnCount(count: Int) extends ParseError
  final case class UnknownEvent(code: String) extends ParseError
  final case class InvalidField(field: String, raw: String, reason: String) extends ParseError
  final case class UnexpectedField(field: String, raw: String) extends ParseError
}

// ---------- Типи полів із smart constructors ----------

sealed abstract case class LotId(value: String)
object LotId {
  private val Pattern = "[A-Za-z0-9_-]{1,20}".r.pattern
  def from(raw: String): Either[ParseError, LotId] =
    if (Pattern.matcher(raw).matches()) Right(new LotId(raw) {})
    else Left(ParseError.InvalidField("lotId", raw, "expected 1-20 chars [A-Za-z0-9_-]"))
}

sealed abstract case class PlayerName(value: String)
object PlayerName {
  private val Pattern = "[A-Za-z0-9_]{1,32}".r.pattern
  def from(raw: String): Either[ParseError, PlayerName] =
    if (Pattern.matcher(raw).matches()) Right(new PlayerName(raw) {})
    else Left(ParseError.InvalidField("player", raw, "expected 1-32 chars [A-Za-z0-9_]"))
}

object Fields {
  val MaxGold: Long = 1000000000000L // захист від переповнення при додаванні кроку

  /** Додатна сума золота, не більша за MaxGold. Без винятків: toLongOption. */
  def gold(field: String, raw: String): Either[ParseError, Long] =
    raw.toLongOption match {
      case None                           => Left(ParseError.InvalidField(field, raw, "not an integer"))
      case Some(v) if v <= 0 || v > MaxGold => Left(ParseError.InvalidField(field, raw, s"out of range 1..$MaxGold"))
      case Some(v)                        => Right(v)
    }

  def optionalGold(field: String, raw: String): Either[ParseError, Option[Long]] =
    if (raw.isEmpty) Right(None) else gold(field, raw).map(Some(_))

  /** Колонка, яка для цієї події має бути порожньою. */
  def empty(field: String, raw: String): Either[ParseError, Unit] =
    if (raw.isEmpty) Right(()) else Left(ParseError.UnexpectedField(field, raw))
}

// ---------- Події журналу ----------

sealed trait LogEvent { def lotId: LotId }
object LogEvent {
  final case class ListedLot(lotId: LotId, startingPrice: Long, minStep: Long, buyoutPrice: Option[Long]) extends LogEvent
  final case class BidMade(lotId: LotId, player: PlayerName, amount: Long) extends LogEvent
  final case class RefundIssued(lotId: LotId, player: PlayerName, amount: Long) extends LogEvent
  final case class BoughtOutLot(lotId: LotId, player: PlayerName, price: Long) extends LogEvent
}

/**
 * Формат рядка: event,p1,p2,p3,p4
 *
 *   LOT_LISTED,lotId,startingPrice,minStep,buyoutPrice(можна порожнє)
 *   BID,lotId,player,amount,
 *   REFUND,lotId,player,amount,
 *   BUYOUT,lotId,player,price,
 */
object EventParser {
  val Header = "event,p1,p2,p3,p4"

  import LogEvent._
  import ParseError._

  def parseLine(line: String): Either[ParseError, LogEvent] = {
    val cols = line.split(",", -1).map(_.trim)
    if (cols.length > 5) Left(WrongColumnCount(cols.length))
    else {
      val p = cols.padTo(5, "")
      p(0) match {
        case "LOT_LISTED" =>
          for {
            id    <- LotId.from(p(1))
            start <- Fields.gold("startingPrice", p(2))
            step  <- Fields.gold("minStep", p(3))
            buy   <- Fields.optionalGold("buyoutPrice", p(4))
          } yield ListedLot(id, start, step, buy)
        case "BID" =>
          for {
            id     <- LotId.from(p(1))
            player <- PlayerName.from(p(2))
            amount <- Fields.gold("amount", p(3))
            _      <- Fields.empty("p4", p(4))
          } yield BidMade(id, player, amount)
        case "REFUND" =>
          for {
            id     <- LotId.from(p(1))
            player <- PlayerName.from(p(2))
            amount <- Fields.gold("amount", p(3))
            _      <- Fields.empty("p4", p(4))
          } yield RefundIssued(id, player, amount)
        case "BUYOUT" =>
          for {
            id     <- LotId.from(p(1))
            player <- PlayerName.from(p(2))
            price  <- Fields.gold("price", p(3))
            _      <- Fields.empty("p4", p(4))
          } yield BoughtOutLot(id, player, price)
        case other => Left(UnknownEvent(other))
      }
    }
  }
}
