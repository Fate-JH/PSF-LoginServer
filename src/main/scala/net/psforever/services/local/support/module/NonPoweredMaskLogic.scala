// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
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
import net.psforever.types.{PlanetSideGUID, Vector3}

/**
 * Masked Vanu module display logic.
 * If the Vanu module is not powered (not charged),
 * other players will see that non-powered visage but
 * the carrier will see it as a "non-powered [type] module".
 * When the module becomes charged, all participants see it the same way.
 *
 * @see [[net.psforever.objects.definition.converter.VanuModuleCanisterConverter.DetailedConstructorData]]
 */
object NonPoweredMaskLogic extends ModuleDisplayLogic {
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
  private def CreatePackets(module: VanuModule): Seq[PlanetSideGamePacket] = {
    if (module.Charged.isInstanceOf[VanuModuleManager.Expiration]) {
      val roamingTime = module.GetRoamingTime()
      module.SetRoamingTime(VanuModule.TimerOff)
      val out = CreatePacketsIfCharged(module)
      module.SetRoamingTime(roamingTime)
      out
    } else {
      CreatePacketsIfCharged(module)
    }
  }

  private def CreatePacketsIfCharged(module: VanuModule): Seq[PlanetSideGamePacket] = {
    if (module.Charged.value) {
      Seq(OCM.apply(module))
    } else {
      Seq(OCM.apply(module), OCM.detailed(module))
    }
  }

  private def CreateMessages(
                              module: VanuModule,
                              zoneChannel: String,
                              carrierExclude: PlanetSideGUID = PlanetSideGUID(0),
                              carrierChannel: String = ""
                            ): Seq[MessageEnvelope] = {
    CreatePackets(module) match {
      case pkt :: Nil =>
        Seq(MessageEnvelope(zoneChannel, SendResponse(pkt)))
      case pkt1 :: pkt2 :: Nil =>
        Seq(
          MessageEnvelope(zoneChannel, carrierExclude, SendResponse(pkt1)),
          MessageEnvelope(carrierChannel, SendResponse(pkt2))
        )
      case _ =>
        Seq()
    }
  }

  def CreatePacket(module: VanuModule): PlanetSideGamePacket = CreatePackets(module).head

  def CreateVanuModuleIcons(zone: Zone, target: ActorRef, roaming: Seq[VanuModule], installed: Seq[VanuModule]): Unit = {
    /*
    Much more complicated than a straight-up display for everyone, each player sees a slightly different set of icons.
    Carriers of non-powered modules see their own icon differently (true type) from how other players see it (non-powered).
     */
    val zoneNumber = zone.Number
    val (carried, dropped) = roaming.partition(_.Carrier.nonEmpty)
    //uncarried modules have a normal separation of visualization
    val iconsForUncarried : Seq[VanuModuleManager.IconInfo] = {
      installed.map { module =>
        (ModuleInfo.IconForModule(module.DisplayFlagType), InstalledModuleColor(module), 0L, module.Position.xy)
      } ++
        dropped.map { module =>
          (ModuleInfo.IconForModule(module.DisplayFlagType), CarriedModuleColor(module), 0L, module.Position.xy)
        }
    }
    //carried modules must be visualized twice: icons for other people, icon for that carrier
    val (carrierGuids, carrierNames, iconsForCarried, infoForCarried) = {
      val (personal, lists) = carried.map { module =>
        val (name, guid) = module.Carrier.map(c => (c.Name, c.GUID)).get
        val color = CarriedModuleColor(module)
        val position = module.Position.xy
        (
          (guid, name),
          (
            (ModuleInfo.IconForModule(module.DisplayFlagType), color, 0L, position),
            (ModuleInfo.IconForModule(module.ValidFlagType), color, 0L, position)
          )
        )
      }.unzip
      val (guids, names) = personal.unzip
      val (icons, info) = lists.unzip
      (guids, names, icons, info)
    }
    val allIconsList = iconsForCarried ++ iconsForUncarried
    //hint: recipients are [players] in a zone, a subset of which is defined by [guids]
    //1. first message is received by all [players], but is rejected by any of [guids]
    //2. all other messages are received and accepted by each of [guids] individually
    zone.LocalEvents ! BundledEnvelope(
      MessageEnvelope(zone.id, carrierGuids.toSet, VanuModuleUpdate(zoneNumber, allIconsList)) +:
        (0 to carrierNames.size).map { index =>
          val iconsOut = infoForCarried(index) +: (allIconsList.take(index) ++ allIconsList.drop(index + 1))
          MessageEnvelope(carrierNames(index), VanuModuleUpdate(zoneNumber, iconsOut))
        }
    )
  }

  def OnExpireTheModule(zone: Zone, module: VanuModule): Unit = {
    val zoneid = zone.id
    module.Carrier match {
      case Some(player) =>
        val playerGuid = player.GUID
        zone.LocalEvents ! BundledEnvelope(
          (
            MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModuleAlarmBeep, module.Position, 15, volume = 1.0f)) +:
              CreateMessages(module, zoneid, playerGuid, player.Name)
            ) :+
            MessageEnvelope(zoneid, SendResponse(ObjectAttachMessage(playerGuid, module.GUID, Player.SpecialCarrySlot)))
        )
      case None =>
        zone.LocalEvents ! BundledEnvelope(
          MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModuleAlarmBeep, module.Position, 15, volume = 1.0f)),
          MessageEnvelope(zoneid, SendResponse(CreatePackets(module)))
        )
    }
  }

  def OnPickupModuleFromCradle(zone: Zone, module: VanuModule, cradle: VanuModuleNode, player: Player): Unit = {
    val zoneid = zone.id
    val playerName = player.Name
    val playerGuid = player.GUID
    val playerPosition = player.Position
    val flagGuid = module.GUID
    val flagType = module.ValidFlagType
    val flagCategory = flagType.category
    module.Position = Vector3.Zero //spawn far out of sight, at first
    val moduleMessages = CreateMessages(module, zoneid, playerGuid, playerName)
    module.Position = playerPosition
    val outSequence =
      Seq(
        MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModulePickup, playerPosition, 15, volume = 0.8f)),
        MessageEnvelope(zoneid, SendResponse(ObjectDetachMessage(cradle.GUID, flagGuid, cradle.Position, 0, 0, 0))),
      ) ++
        moduleMessages ++
        Seq(
          MessageEnvelope(zoneid, SendResponse(ObjectAttachMessage(playerGuid, flagGuid, Player.SpecialCarrySlot))),
          MessageEnvelope(playerName, LocalAction.PlayerCollectsFlag(flagCategory, flagGuid))
        ) ++
        VanuModuleManager.PickUpModuleBroadcast(zone, playerName, player.Faction, playerPosition, flagCategory)
    zone.LocalEvents ! BundledEnvelope(outSequence)
  }

  def OnPickUpModule(zone: Zone, module: VanuModule, player: Player): Unit = {
    val zoneid = zone.id
    val playerName = player.Name
    val playerGuid = player.GUID
    val playerPosition = player.Position
    val flagGuid = module.GUID
    val flagCategory = module.ValidFlagType.category
    val outSequence =
      (
        MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModulePickup, playerPosition, 15, volume = 0.8f)) +:
          CreateMessages(module, zoneid, playerGuid, playerName)
        ) ++
        Seq(
          MessageEnvelope(zoneid, SendResponse(ObjectAttachMessage(playerGuid, flagGuid, Player.SpecialCarrySlot))),
          MessageEnvelope(playerName, LocalAction.PlayerCollectsFlag(flagCategory, flagGuid))
        ) ++
        VanuModuleManager.PickUpModuleBroadcast(zone, playerName, player.Faction, playerPosition, flagCategory)
    zone.LocalEvents ! BundledEnvelope(outSequence)
  }

  def OnEntryBehaviorUncarried(zone: Zone, module: VanuModule): Unit = {
    val zoneid = zone.id
    zone.LocalEvents ! BundledEnvelope(
      MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.LLUMaterialize, module.Position, 15, volume = 0.8f)),
      MessageEnvelope(zoneid, SendResponse(CreatePackets(module)))
    )
  }

  def OnEntryBehaviorWithCarrier(zone: Zone, module: VanuModule, player: Player): Unit = {
    val zoneid = zone.id
    val playerGuid = player.GUID
    val playerName = player.Name
    val flagGuid = module.GUID
    val outSequence =
      CreateMessages(module, zoneid, playerGuid, playerName) ++
        Seq(
          MessageEnvelope(zoneid, SendResponse(ObjectAttachMessage(playerGuid, flagGuid, Player.SpecialCarrySlot))),
          MessageEnvelope(playerName, LocalAction.PlayerCollectsFlag(module.ValidFlagType.category, flagGuid))
        )
    zone.LocalEvents ! BundledEnvelope(outSequence)
  }
}
