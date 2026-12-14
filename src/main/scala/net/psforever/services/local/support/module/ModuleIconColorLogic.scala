// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.services.local.support.module

import net.psforever.objects.serverobject.flag.module.VanuModule
import net.psforever.packet.game.packets.ModuleIconPulseColor
import net.psforever.types.PlanetSideEmpire

/**
 * As per [[ModuleIconPulseColor]], three color states can exist.
 * The icon will flash `Black` if the underlying Vanu Module is dropped onto the ground.
 * The icon will flash `Green` for friendly or `Red` for enemy depending on the faction affiliation of the observer
 * if an underlying Vanu Module is being carried.
 * This `Green`/`Red` dichotomy is also reflected when the module is installed in a facility module cradle.
 * Rather than have each client-facing session deal with the selection process,
 * just ask what their player's faction is and give the session back an answer.
 */
sealed trait ModuleIconColorLogic {
  def ForFaction(faction: PlanetSideEmpire.Value): ModuleIconPulseColor
}

object ModuleIconColorLogic {
  /**
   * The [[ModuleIconPulseColor]] will either be `Green` for faction affiliated or `Red` for faction disagreement.
   * @param targetFaction test faction to meet for a `Green` result
   */
  private class RedGreenModuleColor(targetFaction: PlanetSideEmpire.Value) extends ModuleIconColorLogic {
    def ForFaction(faction: PlanetSideEmpire.Value): ModuleIconPulseColor = {
      if (targetFaction == faction) {
        ModuleIconPulseColor.Green
      } else {
        ModuleIconPulseColor.Red
      }
    }
  }

  /**
   * The [[ModuleIconPulseColor]] will always be `Black`.
   * This is the illusion of choice.
   */
  private case object UncarriedModuleColor extends ModuleIconColorLogic {
    def ForFaction(faction: PlanetSideEmpire.Value): ModuleIconPulseColor = {
      ModuleIconPulseColor.Black
    }
  }

  /**
   * The Vanu module is roaming throughout the zone.
   * All [[ModuleIconPulseColor]] options are available.
   */
  def CarriedModuleColor(module: VanuModule): ModuleIconColorLogic = {
    module.Carrier match {
      case Some(carrier) => new RedGreenModuleColor(carrier.Faction)
      case None => UncarriedModuleColor
    }
  }

  /**
   * The Vanu module is installed in a cradle.
   * Only the opposing [[ModuleIconPulseColor]] options are available.
   */
  def InstalledModuleColor(module: VanuModule): ModuleIconColorLogic = {
    new RedGreenModuleColor(module.Faction)
  }
}
