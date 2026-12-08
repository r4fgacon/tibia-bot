package com.tibiabot.domain.time

import java.time.{Instant, ZonedDateTime}

/** Live Dream Courts boss calculation matching NabBot's `/dreamcourt`.
 *
 *  The Fandom page uses `ceil` in `Template:Dream_Scar_Boss`, which jumps one
 *  second after server save and then stays a day ahead of what NabBot (and the
 *  in-game arena for the current save day) report. NabBot uses the same inputs
 *  with `floor`, so after 10:00 CET Dia is Alptramun while a scraped wiki table
 *  already says Izcandar. Notifications must follow NabBot, not the scrape. */
object DreamScarFormula {

  /** Index order of `Template:Dream_Scar_Boss`. */
  val wikiCycle: Vector[String] = Vector(
    "Maxxenius",
    "Alptramun",
    "Izcandar the Banished",
    "Plagueroot",
    "Malofur Mangrinder"
  )

  /** Hours MediaWiki's `Rashid Location/DST` adds before subtracting 10h:
   *  1 in CET winter, 2 in CEST summer — Berlin's UTC offset in hours. */
  def dstHours(now: ZonedDateTime): Int =
    now.withZoneSameInstant(Clock.Berlin).getOffset.getTotalSeconds / 3600

  /** The boss for a world offset at `epochSecond`, using NabBot's `floor` rule. */
  def boss(epochSecond: Long, dstHours: Int, offset: Int): String = {
    val adjusted = epochSecond + 3600L * dstHours - 10L * 3600
    val days = adjusted.toDouble / 86400.0 + offset.toDouble
    wikiCycle(Math.floorMod(math.floor(days).toLong, wikiCycle.length.toLong).toInt)
  }

  /** Bosses for every named world, plus `"Unknown"` for the default offset. */
  def bossesFor(
    worldOffsets: Map[String, Int],
    defaultOffset: Int,
    at: Instant,
    dstHours: Int
  ): Map[String, String] = {
    val epoch = at.getEpochSecond
    worldOffsets.map { case (world, offset) => world -> boss(epoch, dstHours, offset) } +
      ("Unknown" -> boss(epoch, dstHours, defaultOffset))
  }
}

/** Per-world offsets from `Template:Dream_Scar_Boss/Offsets`.
 *
 *  The template is `{{#expr:base+{{#switch:world|Name=n|...}}}}`. A listed world
 *  has offset `base + n`; a world absent from the switch (or the empty "most
 *  worlds" call) has offset `base`. */
final case class DreamScarOffsets(base: Int, worldExtras: Map[String, Int]) {
  def defaultOffset: Int = base

  def worldOffsets: Map[String, Int] =
    worldExtras.map { case (world, extra) => world -> (base + extra) }
}
