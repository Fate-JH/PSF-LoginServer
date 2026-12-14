// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.services.local.support.module

import net.psforever.objects.definition.converter.OCM
import net.psforever.objects.serverobject.flag.module.VanuModule
import net.psforever.packet.PlanetSideGamePacket

/**
 * Concealed Vanu module display logic.
 * If a module is non-powered,
 * it will display to all players as non-powered.
 * Even a player who picks up the module will not know what the module is until it is charged
 * unless they were the player who collected it from the spawning receptacle.
 */
object NonPoweredDisplayLogic extends StraightforwardModuleDisplay {
  def CreatePacket(module: VanuModule): PlanetSideGamePacket = {
    OCM.apply(module)
  }
}
