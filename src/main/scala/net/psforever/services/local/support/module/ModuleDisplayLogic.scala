// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.services.local.support.module

import akka.actor.ActorRef
import net.psforever.objects.Player
import net.psforever.objects.serverobject.flag.module.{VanuModule, VanuModuleNode}
import net.psforever.objects.zones.Zone
import net.psforever.packet.PlanetSideGamePacket
import net.psforever.packet.game.packets.{ModuleInfo, ObjectAttachMessage, ObjectDetachMessage, TriggeredSound}
import net.psforever.services.base.envelope.{BundledEnvelope, MessageEnvelope}
import net.psforever.services.base.message.SendResponse
import net.psforever.services.local.LocalAction
import net.psforever.services.local.support.{VanuModuleManager, VanuModuleUpdate}
import net.psforever.services.local.support.module.ModuleIconColorLogic.{CarriedModuleColor, InstalledModuleColor}
import net.psforever.types.Vector3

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
   * @see [[net.psforever.services.local.support.VanuModuleUpdate]]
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

trait StraightforwardModuleDisplay extends ModuleDisplayLogic {
  /**
   * Construct an `ObjectCreateMessage` packet for the Vanu module.
   * If the module is expired as per conditions in the Vanu module lifecycle,
   * do not report its remaining roaming time in packet form.
   * This creates an interesting environment while performing "risky actions".
   * @param module Vanu module
   * @return a packet that demonstrates this Vanu module
   * @see [[net.psforever.objects.definition.converter.OCM]]
   * @see [[VanuModule.SetRoamingTime]]
   * @see [[VanuModuleManager.Expiration]]
   */
  private def CreatePacketButSkipRemainingTimeIfExpired(module: VanuModule): PlanetSideGamePacket = {
    if (module.Charged.isInstanceOf[VanuModuleManager.Expiration]) {
      val roamingTime = module.GetRoamingTime()
      module.SetRoamingTime(VanuModule.TimerOff)
      val out = CreatePacket(module)
      module.SetRoamingTime(roamingTime)
      out
    } else {
      CreatePacket(module)
    }
  }

  def CreateVanuModuleIcons(zone: Zone, target: ActorRef, roaming: Seq[VanuModule], installed: Seq[VanuModule]): Unit = {
    val roamingIconInfo = (roaming ++ installed).map { module =>
      (ModuleInfo.IconForModule(module.ValidFlagType), CarriedModuleColor(module), 0L, module.Position.xy)
    }
    val installedIconInfo = (roaming ++ installed).map { module =>
      (ModuleInfo.IconForModule(module.ValidFlagType), InstalledModuleColor(module), 0L, module.Position.xy)
    }
    target ! MessageEnvelope("", VanuModuleUpdate(zone.Number, roamingIconInfo ++ installedIconInfo))
  }

  def OnExpireTheModule(zone: Zone, module: VanuModule): Unit = {
    val zoneid = zone.id
    module.Carrier match {
      case Some(player) =>
        val playerGuid = player.GUID
        zone.LocalEvents ! BundledEnvelope(
          MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModuleAlarmBeep, module.Position, 15, volume = 1.0f)),
          MessageEnvelope(zoneid, SendResponse(
            CreatePacketButSkipRemainingTimeIfExpired(module),
            ObjectAttachMessage(playerGuid, module.GUID, Player.SpecialCarrySlot)
          ))
        )
      case None =>
        zone.LocalEvents ! BundledEnvelope(
          MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModuleAlarmBeep, module.Position, 15, volume = 1.0f)),
          MessageEnvelope(zoneid, SendResponse(CreatePacket(module)))
        )
    }
  }

  def OnPickupModuleFromCradle(zone: Zone, module: VanuModule, cradle: VanuModuleNode, player: Player): Unit = {
    val zoneid = zone.id
    val flagGuid = module.GUID
    val playerName = player.Name
    val playerPosition = player.Position
    val flagType = module.ValidFlagType
    val flagCategory = flagType.category
    module.Position = Vector3.Zero //spawn far out of sight, at first
    module.Position = playerPosition
    zone.LocalEvents ! BundledEnvelope(Seq(
      MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModulePickup, playerPosition, 15, volume = 0.8f)),
      MessageEnvelope(zoneid, SendResponse(
        ObjectDetachMessage(cradle.GUID, flagGuid, cradle.Position, 0, 0, 0),
        CreatePacketButSkipRemainingTimeIfExpired(module),
        ObjectAttachMessage(player.GUID, flagGuid, Player.SpecialCarrySlot)
      )),
      MessageEnvelope(playerName, LocalAction.PlayerCollectsFlag(flagCategory, flagGuid))
    ) ++ VanuModuleManager.PickUpModuleBroadcast(zone, playerName, player.Faction, playerPosition, flagCategory))
  }

  def OnPickUpModule(zone: Zone, module: VanuModule, player: Player): Unit = {
    val zoneid = module.Zone.id
    val playerName = player.Name
    val playerPosition = player.Position
    val flagGuid = module.GUID
    val flagCategory = module.ValidFlagType.category
    module.Carrier = Some(player)
    player.Carrying = Some(flagCategory)
    zone.LocalEvents ! BundledEnvelope(Seq(
      MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModulePickup, playerPosition, 15, volume = 0.8f)),
      MessageEnvelope(zoneid, SendResponse(
        CreatePacketButSkipRemainingTimeIfExpired(module),
        ObjectAttachMessage(player.GUID, flagGuid, Player.SpecialCarrySlot)
      )),
      MessageEnvelope(playerName, LocalAction.PlayerCollectsFlag(flagCategory, flagGuid))
    ) ++ VanuModuleManager.PickUpModuleBroadcast(zone, playerName, player.Faction, playerPosition, flagCategory))
  }

  def OnEntryBehaviorUncarried(zone: Zone, module: VanuModule): Unit = {
    val zoneid = zone.id
    zone.LocalEvents ! BundledEnvelope(
      MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.LLUMaterialize, module.Position, 15, volume = 0.8f)),
      MessageEnvelope(zoneid, SendResponse(CreatePacket(module)))
    )
  }

  def OnEntryBehaviorWithCarrier(zone: Zone, module: VanuModule, player: Player): Unit = {
    val zoneid = zone.id
    val flagGuid = module.GUID
    zone.LocalEvents ! BundledEnvelope(
      MessageEnvelope(zoneid, SendResponse(
        CreatePacketButSkipRemainingTimeIfExpired(module),
        ObjectAttachMessage(player.GUID, flagGuid, Player.SpecialCarrySlot)
      )),
      MessageEnvelope(player.Name, LocalAction.PlayerCollectsFlag(module.ValidFlagType.category, flagGuid))
    )
  }
}
