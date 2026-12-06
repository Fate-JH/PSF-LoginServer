// Copyright (c) 2026 PSForever
package net.psforever.services.base.envelope

import net.psforever.objects.Default
import net.psforever.types.PlanetSideGUID

object AllEnvelopes {
  final val DefaultFilterSet: Set[PlanetSideGUID] = Set(Default.GUID0)
}

/**
 * Base of all envelope classes.
 * Defines a channel and a filter, both of which server the purpose of routing the message to its destination.
 */
trait AllEnvelopes {
  /** set of subscribers on an event system bus that the envelope should reach */
  def channel: String
  /** specific subscriber endpoints to be excluded (the subscriber should filter themselves upon receipt) */
  def filter: Set[PlanetSideGUID]

  val time: Long = System.currentTimeMillis()
}
