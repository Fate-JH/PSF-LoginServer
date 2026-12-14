// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.objects.serverobject.flag.base

import net.psforever.objects.serverobject.structures.AmenityDefinition

class FlagSocketDefinition(private val objectId: Int, val ValidFlagType: CarriableFlag)
  extends AmenityDefinition(objectId)
    with DesignatedFlagType {
  Name = "flag_socket"
}
