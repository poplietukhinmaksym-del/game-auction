package auction

/** Запуск: sbt "runMain auction.ImportMain generated/auction_events.csv" */
object ImportMain extends App {
  private val path = args.headOption.getOrElse("generated/auction_events.csv")
  private val t0   = System.nanoTime()
  private val r    = EventImporter.importFile(path)
  private val ms   = (System.nanoTime() - t0) / 1000000

  private def kind(x: Any): String = x.getClass.getSimpleName.stripSuffix("$")

  println(s"File:               $path")
  println(s"Records:            ${r.totalRecords}  (imported in $ms ms)")
  println(s"Accepted events:    ${r.acceptedEvents}")
  println(f"Parse errors:       ${r.parseErrors.size}%d  (${r.parseErrors.size * 100.0 / r.totalRecords}%.2f%%)")
  r.parseErrors.groupBy(e => kind(e.error)).toVector.sortBy(_._1).foreach { case (k, v) => println(f"   $k%-18s ${v.size}") }
  println(s"Rule violations:    ${r.ruleViolations.size}")
  r.ruleViolations.groupBy(v => kind(v.error)).toVector.sortBy(_._1).foreach { case (k, v) => println(f"   $k%-18s ${v.size}") }

  println("First parse errors:")
  r.parseErrors.take(5).foreach(e => println(s"   line ${e.line}: '${e.raw}' -> ${e.error}"))
  println("First rule violations:")
  r.ruleViolations.take(5).foreach(v => println(s"   line ${v.line}: ${v.event} -> ${v.error}"))

  val h = r.house
  println()
  println(s"Lots:               ${h.lotCount} (open ${h.openLots}, bought out ${h.closedLots})")
  println(s"Total bids:         ${h.totalBids}")
  println(s"Total refunded:     ${h.totalRefunded}")
  println(s"Buyout volume:      ${h.totalBuyoutVolume}")
  println(s"Gold in escrow:     ${h.goldHeldInEscrow}")
  println(s"Top lots by price:  ${h.topLotsByPrice(3)}")
  println(s"Top lots by bids:   ${h.topLotsByBids(3)}")
  println(s"Top bidders:        ${h.topBidders(3)}")

  val inv = h.invariantViolations
  println()
  println(if (inv.isEmpty) "Invariants: OK" else s"Invariants VIOLATED (${inv.size}):\n" + inv.take(5).mkString("   ", "\n   ", ""))
}
