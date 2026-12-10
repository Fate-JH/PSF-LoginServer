// Copyright (c) 2026 PSForever
package net.psforever.services.local.support.module

import akka.actor.ActorRef
import net.psforever.objects.Player
import net.psforever.objects.serverobject.flag.module.{VanuModule, VanuModuleNode}
import net.psforever.objects.zones.Zone
import net.psforever.packet.PlanetSideGamePacket
import net.psforever.services.local.support.VanuModuleUpdate

trait ModuleDisplayLogic {
  /**
   * Custom Vanu module object create packet suitable for global observers.
   * @param module Vanu module
   * @return the object creation packet
   */
  def CreatePacket(module: VanuModule): PlanetSideGamePacket

  /**
   * Curate the data for Vanu module information to display icons for the indicated zone.
   * @param zone zone where the icons are relevant
   * @param target endpoint to which to dispatch the resulting message
   * @param roaming list of modules that are carried or dropped throughout the zone
   * @param installed list of modules installed in a facility
   * @see [[VanuModuleUpdate]]
   * @see [[net.psforever.packet.game.packets.VanuModuleUpdateMessage]]
   */
  def CreateVanuModuleIcons(zone: Zone, target: ActorRef, roaming: Seq[VanuModule], installed: Seq[VanuModule]): Unit

  /**
   * After a Vanu module has roamed long enough outside of a valid receptacle,
   * it will expire, which indicates that it will explode eventually.
   * @param zone zone where the module is located
   * @param module Vanu module that has expired
   */
  def OnExpireTheModule(zone: Zone, module: VanuModule): Unit

  /**
   * A Vanu module, having previously been installed in a receptacle, is collected by a player to be carried around.
   * @param zone zone where the module is located
   * @param module Vanu module in the cradle
   * @param cradle storage receptacle for the Vanu module
   * @param player player that will carry the Vanu module after it has been collected
   */
  def OnPickupModuleFromCradle(zone:Zone, module: VanuModule, cradle: VanuModuleNode, player: Player): Unit

  /**
   * A Vanu module, having previously been dropped on the ground, is collected by a player to be carried around.
   * @param zone zone where the module is located
   * @param module Vanu module found dropped on the ground
   * @param player player who would be the carrier for the Vanu module
   */
  def OnPickUpModule(zone: Zone, module: VanuModule, player: Player): Unit

  /**
   * Appropriately deal with a newly-spawned and registered Vanu module.
   * @param zone zone to which the Vanu module was registered
   * @param module newly-spawned and registered Vanu module
   */
  def OnEntryBehaviorUncarried(zone: Zone, module: VanuModule): Unit

  /**
   * Appropriately deal with a newly-spawned and registered Vanu module,
   * making certain it is acknowledged by any player who carried it between zones.
   * @param zone zone to which the Vanu module was registered
   * @param module newly-spawned and registered Vanu module
   * @param player player who carried the Vanu module between zones
   */
  def OnEntryBehaviorWithCarrier(zone: Zone, module: VanuModule, player: Player): Unit
}
