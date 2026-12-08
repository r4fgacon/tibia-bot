package com.tibiabot.discord

import com.typesafe.scalalogging.StrictLogging
import net.dv8tion.jda.api.JDA
import net.dv8tion.jda.api.entities.Icon

import scala.jdk.CollectionConverters._
import scala.util.control.NonFatal

/** Ensures the bot's own application emojis exist for the icons we ship in
 *  `resources/application-emojis/`.
 *
 *  Application emojis live on the Discord application, not on a guild — they do
 *  not spend a server's emoji slots, and the bot can use them in every guild it
 *  posts to. On boot we create any that are missing and leave existing ones
 *  alone, so a redeploy is idempotent.
 *
 *  Returns `name -> <:name:id>` / `<a:name:id>` for [[com.tibiabot.Config]] to
 *  prefer over the hard-coded snowflakes in discord.conf (those IDs belong to
 *  the public bot's emoji server and do not render on a dedicated install). */
final class ApplicationEmojiSync(jda: JDA) extends StrictLogging {

  def sync(): Map[String, String] = {
    val existing =
      try jda.retrieveApplicationEmojis().complete().asScala
        .map(emoji => emoji.getName.toLowerCase -> emoji).toMap
      catch {
        case NonFatal(error) =>
          logger.warn(s"Could not list application emojis — keeping discord.conf ids: ${error.getMessage}")
          return Map.empty
      }

    ApplicationEmojiSync.Bundled.flatMap { case (name, resource) =>
      existing.get(name.toLowerCase) match {
        case Some(emoji) =>
          Some(name -> emoji.getFormatted)
        case None =>
          create(name, resource).map(emoji => name -> emoji.getFormatted)
      }
    }.toMap
  }

  private def create(name: String, resource: String): Option[net.dv8tion.jda.api.entities.emoji.ApplicationEmoji] = {
    val stream = Option(getClass.getResourceAsStream(resource))
    stream match {
      case None =>
        logger.warn(s"Application emoji resource missing: $resource")
        None
      case Some(in) =>
        try {
          val icon = Icon.from(in)
          val created = jda.createApplicationEmoji(name, icon).complete()
          logger.info(s"Registered application emoji :$name: (${created.getId})")
          Some(created)
        } catch {
          case NonFatal(error) =>
            logger.warn(s"Could not register application emoji :$name:: ${error.getMessage}")
            None
        } finally in.close()
    }
  }
}

object ApplicationEmojiSync {

  /** Short Discord emoji name → classpath resource under `/application-emojis/`. */
  val Bundled: List[(String, String)] = List(
    "nemesis" -> "/application-emojis/nemesis.png",
    "archfoe" -> "/application-emojis/archfoe.png",
    "bane" -> "/application-emojis/bane.png",
    "summon" -> "/application-emojis/summon.png",
    "allyguild" -> "/application-emojis/allyguild.png",
    "otherguild" -> "/application-emojis/otherguild.png",
    "enemyguild" -> "/application-emojis/enemyguild.png",
    "ally" -> "/application-emojis/ally.png",
    "enemy" -> "/application-emojis/enemy.png",
    "mortalkombat" -> "/application-emojis/mortalkombat.png",
    "zelos" -> "/application-emojis/zelos.gif",
    "library" -> "/application-emojis/library.gif",
    "hod" -> "/application-emojis/hod.gif",
    "feru" -> "/application-emojis/feru.gif",
    "cube" -> "/application-emojis/cube.png",
    "greenhorn" -> "/application-emojis/greenhorn.png",
    "scrapper" -> "/application-emojis/scrapper.png",
    "warlord" -> "/application-emojis/warlord.png",
    "inq" -> "/application-emojis/inq.png",
    "kilmaresh" -> "/application-emojis/kilmaresh.png",
    "exiva" -> "/application-emojis/exiva.png",
    "indent" -> "/application-emojis/indent.png",
    "daily" -> "/application-emojis/daily.png",
    "news" -> "/application-emojis/news.gif",
    "levelup" -> "/application-emojis/levelup.png",
    "lvldown" -> "/application-emojis/lvldown.png",
    "green_start" -> "/application-emojis/green_start.png",
    "green_mid" -> "/application-emojis/green_mid.png",
    "green_end" -> "/application-emojis/green_end.png",
    "red_start" -> "/application-emojis/red_start.png",
    "red_mid" -> "/application-emojis/red_mid.png",
    "red_end" -> "/application-emojis/red_end.png",
    "empty_start" -> "/application-emojis/empty_start.png",
    "empty_mid" -> "/application-emojis/empty_mid.png",
    "empty_end" -> "/application-emojis/empty_end.png",
    "bagprimal" -> "/application-emojis/bagprimal.gif",
    "hazard" -> "/application-emojis/hazard.png",
    "yes" -> "/application-emojis/yes.png",
    "no" -> "/application-emojis/no.png",
    "letter" -> "/application-emojis/letter.png",
    "gold" -> "/application-emojis/gold.gif",
    "boss" -> "/application-emojis/boss.png",
    "creature" -> "/application-emojis/creature.png",
    "torchon" -> "/application-emojis/torchon.png",
    "torchoff" -> "/application-emojis/torchoff.png",
    "satchel" -> "/application-emojis/satchel.png",
    "dreamscar" -> "/application-emojis/dreamscar.gif",
    "masslog" -> "/application-emojis/masslog.png",
    "plunder" -> "/application-emojis/plunder.gif",
    "phosphorus" -> "/application-emojis/phosphorus.gif",
    "soulwar" -> "/application-emojis/soulwar.gif",
    "bakragore" -> "/application-emojis/bakragore.gif",
    "primal" -> "/application-emojis/primal.gif",
    "bounty" -> "/application-emojis/bounty.png",
    "drome" -> "/application-emojis/drome.png",
    "sword" -> "/application-emojis/sword.gif",
    "club" -> "/application-emojis/club.gif",
    "axe" -> "/application-emojis/axe.gif",
    "bow" -> "/application-emojis/bow.gif",
    "shield" -> "/application-emojis/shield.gif",
    "fist" -> "/application-emojis/fist.gif",
    "mlvl" -> "/application-emojis/mlvl.gif",
    "tcstack" -> "/application-emojis/tcstack.gif",
    "avatarofstorm" -> "/application-emojis/avatarofstorm.gif",
    "covet" -> "/application-emojis/covet.gif",
    "desire" -> "/application-emojis/desire.gif",
    "boostedboss" -> "/application-emojis/boostedboss.gif",
    "boostedcreature" -> "/application-emojis/boostedcreature.gif",
    "parcel" -> "/application-emojis/parcel.png",
    "theurgic" -> "/application-emojis/theurgic.png",
    "tc" -> "/application-emojis/tc.png",
    "healing" -> "/application-emojis/healing.png"
  )
}
