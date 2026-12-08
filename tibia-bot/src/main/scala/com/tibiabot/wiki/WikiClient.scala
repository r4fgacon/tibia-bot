package com.tibiabot.wiki

import com.tibiabot.domain.DreamScarSnapshot
import com.tibiabot.domain.time.DreamScarOffsets

/** Port over the Fandom (TibiaWiki) pages the bot scrapes. Constructing an
 *  implementation must do NO I/O — fetches happen only when these are called. */
trait WikiClient {
  /** The Dream Courts boss-of-the-day table, with the day the page was
   *  rendered for so the caller can tell a stale cached render from a fresh one. */
  def dreamScarSnapshot(): DreamScarSnapshot
  /** Per-world offsets from `Template:Dream_Scar_Boss/Offsets`. */
  def dreamScarOffsets(): DreamScarOffsets
  /** The ordered list of creature names. */
  def creatureNames(): List[String]
}
