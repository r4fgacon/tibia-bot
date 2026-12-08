package com.tibiabot.wiki

import com.tibiabot.domain.{BossEntry, DreamScarSnapshot}
import com.tibiabot.domain.time.DreamScarOffsets
import org.jsoup.Jsoup

import java.time.DayOfWeek
import scala.jdk.CollectionConverters._
import scala.util.Try
import scala.util.matching.Regex

/** Pure HTML parsing for the Fandom wiki pages, split out from the HTTP fetch so
 *  it can be unit-tested with fixture HTML. Logic moved verbatim from BotApp's
 *  fetchDreamScarBosses / fetchCreatureNames. */
object FandomWikiParser {

  /** The page opens with "Today is Wednesday and the Dream Scar boss on most
   *  worlds should be …" — the day the cached render was built for. */
  private val TodayIs = """Today is (\w+)""".r

  /** The same sentence names the default-offset boss. Stop at the period so a
   *  later sentence can't get pulled in. */
  private val MostWorlds = """boss on most worlds should be ([^.]+)""".r

  private val OffsetsBase = """#expr:(\d+)\+""".r
  private val OffsetWorld: Regex = """\|([A-Za-z]+)=(\d+)""".r

  /** The boss table, the day the page thinks it is, and the most-worlds boss,
    *  together — a caller checking freshness needs all three from the same read. */
  def parseDreamScarSnapshot(html: String): DreamScarSnapshot =
    DreamScarSnapshot(parseDreamScarDay(html), parseDreamScarBosses(html), parseMostWorldsBoss(html))

  /** The weekday the page states it was rendered for, if it states one. Read
   *  off the document's text rather than its markup, since the sentence is
   *  plain prose interrupted by links. */
  def parseDreamScarDay(html: String): Option[DayOfWeek] =
    TodayIs.findFirstMatchIn(Jsoup.parse(html).text())
      .flatMap(m => Try(DayOfWeek.valueOf(m.group(1).toUpperCase)).toOption)

  /** The boss the opening sentence names for most worlds, if it names one. */
  def parseMostWorldsBoss(html: String): Option[String] =
    MostWorlds.findFirstMatchIn(Jsoup.parse(html).text())
      .map(_.group(1).trim)
      .filter(_.nonEmpty)

  /** World extras from `Template:Dream_Scar_Boss/Offsets` wikitext. */
  def parseDreamScarOffsets(wikitext: String): Option[DreamScarOffsets] =
    OffsetsBase.findFirstMatchIn(wikitext).map { baseMatch =>
      val extras = OffsetWorld
        .findAllMatchIn(wikitext)
        .map(m => m.group(1) -> m.group(2).toInt)
        .toMap
      DreamScarOffsets(baseMatch.group(1).toInt, extras)
    }

  def parseDreamScarBosses(html: String): List[BossEntry] = {

    val doc = Jsoup.parse(html)

    val table = doc.select("table.wikitable").first()

    val tableEntries =
      if (table == null) Nil
      else {
        table.select("tr")
          .asScala
          .drop(1)
          .flatMap { row =>
            val cols = row.select("td").asScala
            if (cols.size >= 2)
              Some(BossEntry(cols(0).text().trim, cols(1).text().trim))
            else None
          }
          .toList
      }

    val fallbackBoss =
      Option(doc.select("div.mp-rashid").first())
        .map(_.select("a").asScala.map(_.text().trim).filter(_.nonEmpty))
        .flatMap(_.find(_ != "Dream Scar")) // skip page link

    val fallbackEntry =
      fallbackBoss.map(b => BossEntry("Unknown", b)).toList

    tableEntries ++ fallbackEntry
  }

  def parseCreatureNames(html: String): List[String] = {
    val doc = Jsoup.parse(html)
    doc.select("a")
      .asScala
      .flatMap { link =>
        val href = link.attr("href")
        val text = link.text().trim
        // creature pages are /wiki/Creature_Name
        if (
          href.startsWith("/wiki/") &&
          text.nonEmpty &&
          !text.contains(":") &&
          !href.contains("List_of_Creatures")
        ) {
          Some(text)
        } else {
          None
        }
      }
      .distinct
      .toList
  }
}
