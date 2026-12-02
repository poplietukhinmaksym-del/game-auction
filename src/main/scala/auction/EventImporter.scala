package auction

import scala.io.{Codec, Source}
import scala.util.Using

final case class LineError(line: Int, raw: String, error: ParseError)
final case class NumberedEvent(line: Int, event: LogEvent)
final case class RuleViolation(line: Int, event: LogEvent, error: AuctionError)

final case class ImportReport(
    totalRecords: Int,
    parseErrors: Vector[LineError],
    ruleViolations: Vector[RuleViolation],
    house: AuctionHouse
) {
  def acceptedEvents: Int = totalRecords - parseErrors.size - ruleViolations.size
}

object EventImporter {

  /** Фаза 1: парсинг. Кожен рядок -> Either, пакетне розділення partitionMap. */
  def parseAll(lines: Iterator[String]): (Vector[LineError], Vector[NumberedEvent]) = {
    val parsed: Vector[Either[LineError, NumberedEvent]] =
      lines.zipWithIndex
        .map { case (raw, i) => (i + 1, raw) }
        .filterNot { case (_, raw) => raw.trim == EventParser.Header }
        .map { case (n, raw) =>
          EventParser.parseLine(raw)
            .left.map(e => LineError(n, raw, e))
            .map(ev => NumberedEvent(n, ev))
        }
        .toVector
    parsed.partitionMap(identity)
  }

  /** Фаза 2: fold валідних подій у стан; заборонені операції збираються окремо. */
  def replay(events: Vector[NumberedEvent]): (AuctionHouse, Vector[RuleViolation]) =
    events.foldLeft((AuctionHouse.empty, Vector.empty[RuleViolation])) {
      case ((house, violations), NumberedEvent(n, ev)) =>
        house.handle(ev) match {
          case Right(next) => (next, violations)
          case Left(err)   => (house, violations :+ RuleViolation(n, ev, err))
        }
    }

  def importLines(lines: Iterator[String]): ImportReport = {
    val (parseErrors, events)    = parseAll(lines)
    val (house, ruleViolations) = replay(events)
    ImportReport(parseErrors.size + events.size, parseErrors, ruleViolations, house)
  }

  def importFile(path: String): ImportReport =
    Using.resource(Source.fromFile(path)(Codec.UTF8))(src => importLines(src.getLines()))
}
