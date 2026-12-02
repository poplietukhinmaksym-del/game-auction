package auction

/** Демонстраційний сценарій: запуск через `sbt run`. */
object Main extends App {

  private def attempt(
      a: Auction,
      label: String
  )(op: Auction => Either[AuctionError, Auction]): Auction =
    op(a) match {
      case Right(next) => println(s"[OK]     $label"); next
      case Left(err)   => println(s"[REJECT] $label -> $err"); a
    }

  private def summary(a: Auction): Unit = {
    println("  --- status ---")
    println(s"  item:            ${a.item}")
    println(s"  open:            ${a.isOpen}")
    println(s"  leader:          ${a.leader.getOrElse("-")}")
    println(s"  highest bid:     ${a.highestBid.map(_.amount).getOrElse("-")}")
    println(s"  total bids:      ${a.totalBids}")
    println(s"  start -> now:    ${a.startingPrice} -> ${a.currentPrice} (diff ${a.priceDifference})")
    println(s"  next min bid:    ${a.minimumNextBid}")
    println(s"  total refunded:  ${a.totalRefunded}")
    println()
  }

  val lot = Auction
    .list("Abyss Sword", startingPrice = 100, minStep = 10, buyoutPrice = Some(500))
    .fold(e => sys.error(s"Cannot list lot: $e"), identity)

  println("=== Auction started ===")
  summary(lot)

  val a1 = attempt(lot, "Alice bids 100")(_.placeBid("Alice", 100))
  val a2 = attempt(a1, "Bob bids 105 (step too small)")(_.placeBid("Bob", 105))
  val a3 = attempt(a2, "Bob bids 120")(_.placeBid("Bob", 120))
  val a4 = attempt(a3, "Bob bids 150 (already leading)")(_.placeBid("Bob", 150))
  val a5 = attempt(a4, "Alice bids 130")(_.placeBid("Alice", 130))
  val a6 = attempt(a5, "Carol bids 135 (step too small)")(_.placeBid("Carol", 135))
  val a7 = attempt(a6, "Carol bids 150")(_.placeBid("Carol", 150))

  println()
  println("=== After bidding ===")
  summary(a7)

  val a8 = attempt(a7, "Dave buys out for 500")(_.buyOut("Dave"))
  val a9 = attempt(a8, "Alice bids 600 (auction closed)")(_.placeBid("Alice", 600))

  println()
  println("=== After buyout ===")
  summary(a9)
  println(s"  winner: ${a9.buyoutWinner}")
  println()
  println("=== Event log ===")
  a9.events.zipWithIndex.foreach { case (e, i) => println(f"  ${i + 1}%2d. $e") }
}
