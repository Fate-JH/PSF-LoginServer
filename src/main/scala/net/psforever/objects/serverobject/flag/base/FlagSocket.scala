// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.objects.serverobject.flag.base

import net.psforever.objects.serverobject.structures.Amenity

/**
 * Represent a special entity into which a flag can be installed.
 */
trait FlagSocket
  extends Amenity
    with DesignatedFlagType {
  private var currFlag: Option[OwnedFlag] = None
  private var lastFlag: Option[OwnedFlag] = None

  /**
   * The flag that is currently installed into this socket.
   */
  def CurrentFlag: Option[OwnedFlag] = currFlag

  /**
   * Set a flag as being currently installed into this socket.
   */
  def CurrentFlag_=(flag: OwnedFlag): Option[OwnedFlag] = CurrentFlag_=(Some(flag))

  /**
   * Set a flag as being currently installed into this socket.
   * Can also indicate that no flsg (`None`) is installed.
   */
  def CurrentFlag_=(flag: Option[OwnedFlag]): Option[OwnedFlag] = {
    lastFlag = flag.orElse(lastFlag)
    currFlag = flag
    CurrentFlag
  }

  /**
   * The flag installed in this socket before the current one (or lack of a current one).
   */
  def PreviousFlag: Option[OwnedFlag] = lastFlag

  /**
   * Forget about the previous flag installed in this socket so as long as no flag is currently installed in this socket.
   */
  def ClearOldFlagData(): Unit = {
    if (currFlag.isEmpty) {
      lastFlag = None
    }
  }
}
