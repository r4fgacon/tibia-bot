package com.tibiabot.domain.time

import java.time.DayOfWeek

/** The Dream Courts (Dream Scar) boss-of-the-day rotation.
 *  https://tibia.fandom.com/wiki/Template:Dream_Scar_Boss/Offsets */
object DreamScarCycle {

  val bossCycle: Vector[String] = Vector(
    "Plagueroot",
    "Malofur Mangrinder",
    "Maxxenius",
    "Alptramun",
    "Izcandar the Banished"
  )

  val indexOfBoss: Map[String, Int] = bossCycle.zipWithIndex.toMap

  /** True if `name` is one of the Dream Courts boss-of-the-day bosses
   *  (case-insensitive). Single source of truth for "is this a Dream Court boss". */
  def isDreamCourtBoss(name: String): Boolean =
    bossCycle.exists(_.equalsIgnoreCase(name))

  /** Shift each world's boss to the next in the cycle; unknown bosses are kept
   *  unchanged. Extracted verbatim from `BotApp.shiftAllBossesUp`. */
  def shiftAllBossesUp(current: Map[String, String]): Map[String, String] =
    shiftAllBossesUp(current, 1)

  /** As above, but `steps` days forward at once — used to bring a wiki render
   *  that was cached some days ago up to the current game day. */
  def shiftAllBossesUp(current: Map[String, String], steps: Int): Map[String, String] =
    current.map { case (world, boss) =>
      val nextBoss = indexOfBoss.get(boss) match {
        case Some(idx) => bossCycle(Math.floorMod(idx + steps, bossCycle.length))
        case None      => boss
      }
      world -> nextBoss
    }

  /** How many days behind `expected` a render dated `rendered` is, 0-6. The
   *  rotation advances exactly one step per day, so this doubles as the number
   *  of shifts needed to bring that render up to date.
   *
   *  Weekdays are all the page gives us, so this can't tell "yesterday" from
   *  "eight days ago" — fine in practice, since what it exists to catch is a
   *  cache that hasn't rolled over yet. */
  def daysBehind(rendered: DayOfWeek, expected: DayOfWeek): Int =
    Math.floorMod(expected.getValue - rendered.getValue, 7)

  /** Steps forward through the cycle that turn `from` into `to`, 0-4. None when
   *  either name isn't a Dream Courts boss. */
  def stepsForward(from: String, to: String): Option[Int] =
    for {
      start <- indexOfBoss.get(from)
      end <- indexOfBoss.get(to)
    } yield Math.floorMod(end - start, bossCycle.length)

  /** The boss named most often. On a tie, the first one in `bosses` wins. */
  def modalBoss(bosses: Iterable[String]): Option[String] = {
    val names = bosses.iterator.filter(_.nonEmpty).toList
    if (names.isEmpty) None
    else {
      val counts = names.groupBy(identity).view.mapValues(_.size)
      val best = counts.values.max
      names.find(name => counts(name) == best)
    }
  }

  /** Shift a per-world table until its most common boss is `mostWorlds`.
   *
   *  The page's "most worlds" sentence and the DPL table are cached apart, so
   *  the sentence can already name today's default boss while the rows are
   *  still yesterday's. The default offset is what most worlds share, so the
   *  majority of the table is that phase. Returns the map and how many days it
   *  was moved; 0 when there is nothing to correct. */
  def alignTableToMostWorlds(
    bosses: Map[String, String],
    mostWorlds: Option[String]
  ): (Map[String, String], Int) = {
    val steps = (for {
      header <- mostWorlds
      mode <- modalBoss(bosses.values)
      gap <- stepsForward(mode, header)
    } yield gap).getOrElse(0)
    if (steps == 0) (bosses, 0)
    else (shiftAllBossesUp(bosses, steps), steps)
  }

  /** The boss for `world`, matching the world name without caring about case.
   *  A miss falls back to the page's default ("Unknown", the most-worlds boss)
   *  and then to the literal "Unknown". */
  def bossFor(bosses: Map[String, String], world: String): String = {
    val name = world.trim
    bosses
      .get(name)
      .orElse(bosses.collectFirst { case (key, boss) if key.equalsIgnoreCase(name) => boss })
      .orElse(bosses.get("Unknown"))
      .getOrElse("Unknown")
  }
}
