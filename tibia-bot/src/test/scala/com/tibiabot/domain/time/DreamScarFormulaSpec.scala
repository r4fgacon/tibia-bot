package com.tibiabot.domain.time

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.time.{Instant, ZonedDateTime}

class DreamScarFormulaSpec extends AnyFunSuite with Matchers {

  // 08 Dec 2026 10:00 CET = 09:00 UTC — Dia offset 6.
  private val ss = Instant.parse("2026-12-08T09:00:00Z")
  private val afterSs = ss.plusSeconds(1)
  private val afternoon = Instant.parse("2026-12-08T14:00:00Z")

  test("floor matches NabBot for Dia after today's server save") {
    DreamScarFormula.boss(afterSs.getEpochSecond, dstHours = 1, offset = 6) shouldBe "Alptramun"
    DreamScarFormula.boss(afternoon.getEpochSecond, dstHours = 1, offset = 6) shouldBe "Alptramun"
  }

  test("ceil would be a day ahead of NabBot for most of the save day") {
    val adjusted = afterSs.getEpochSecond + 3600L - 10L * 3600
    val days = adjusted.toDouble / 86400.0 + 6.0
    DreamScarFormula.wikiCycle(Math.floorMod(math.ceil(days).toLong, 5).toInt) shouldBe
      "Izcandar the Banished"
  }

  test("most-worlds default offset is Malofur by floor today after SS") {
    DreamScarFormula.boss(afterSs.getEpochSecond, dstHours = 1, offset = 4) shouldBe "Malofur Mangrinder"
  }

  test("dstHours follows Berlin's UTC offset") {
    val winter = ZonedDateTime.of(2026, 12, 8, 12, 0, 0, 0, Clock.Berlin)
    val summer = ZonedDateTime.of(2026, 7, 8, 12, 0, 0, 0, Clock.Berlin)
    DreamScarFormula.dstHours(winter) shouldBe 1
    DreamScarFormula.dstHours(summer) shouldBe 2
  }

  test("bossesFor fills every world and the Unknown default") {
    val offsets = Map("Dia" -> 6, "Antica" -> 5)
    val bosses = DreamScarFormula.bossesFor(offsets, defaultOffset = 4, at = afterSs, dstHours = 1)
    bosses("Dia") shouldBe "Alptramun"
    bosses("Antica") shouldBe "Maxxenius"
    bosses("Unknown") shouldBe "Malofur Mangrinder"
  }

  test("parse offsets base and Dia from the template shape") {
    val wikitext =
      """{{#expr:4+{{#switch:{{{1}}}
        ||Dia=2
        ||Antica=1
        ||0
        }}}}""".stripMargin
    val parsed = com.tibiabot.wiki.FandomWikiParser.parseDreamScarOffsets(wikitext).get
    parsed.base shouldBe 4
    parsed.defaultOffset shouldBe 4
    parsed.worldOffsets("Dia") shouldBe 6
    parsed.worldOffsets("Antica") shouldBe 5
  }
}
