// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.services.local.support.module

import net.psforever.objects.definition.converter.OCM
import net.psforever.objects.serverobject.flag.module.VanuModule
import net.psforever.packet.PlanetSideGamePacket

/**
 * WYSIWYG Vanu module display logic.
 * Every player on the map sees the same Vanu module
 * regardless of its internal state or any external constraints.
 */
object NormalDisplayLogic extends StraightforwardModuleDisplay {
  def CreatePacket(module: VanuModule): PlanetSideGamePacket = {
    OCM.detailed(module)
  }
}
