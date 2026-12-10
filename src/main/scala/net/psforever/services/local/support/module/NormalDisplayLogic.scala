// Copyright (c) 2026 PSForever
package net.psforever.services.local.support.module

import akka.actor.ActorRef
import net.psforever.objects.Player
import net.psforever.objects.definition.converter.OCM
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

/**
 * WYSIWYG Vanu module display logic.
 * Every player on the map sees the same Vanu module
 * regardless of its internal state or any external constraints.
 */
object NormalDisplayLogic extends ModuleDisplayLogic {
  def CreatePacket(module: VanuModule): PlanetSideGamePacket = {
    OCM.detailed(module)
  }

  /**
   * Construct an `ObjectCreateMessage` packet for the Vanu module.
   * If the module is expired as per conditions in the Vanu module lifecycle,
   * do not report its remaining roaming time in packet form.
   * This creates an interesting environment while performing "risky actions".
   * @param module Vanu module
   * @return a packet that demonstrates this Vanu module
   * @see [[OCM]]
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
