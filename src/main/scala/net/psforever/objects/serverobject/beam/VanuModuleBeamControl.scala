// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.objects.serverobject.beam

import akka.actor.{Actor, Cancellable}
import net.psforever.objects.Player
import net.psforever.objects.serverobject.CommonMessages
import net.psforever.objects.serverobject.flag.module.VanuModule
import net.psforever.objects.sourcing.SourceEntry
import net.psforever.objects.vital.Vitality
import net.psforever.objects.vital.etc.VanuModuleBeamReason
import net.psforever.objects.vital.interaction.DamageInteraction
import net.psforever.services.local.support.{VanuModuleEnvelope, VanuModuleManager}

import scala.collection.mutable
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration._

object VanuModuleBeamControl {
  /** How long after successful charging interaction
   * that a player may skip interaction with the beam and yet still be protected from its deadly effects. */
  final val ProtectionDuration: Long = 5000L

  /**
   * Message regarding the charging process being ended.
   * Does not report how the process ended.
   * @param player player who was carrying the module
   * @param module Vanu module subject to charging
   */
  case class ChargeEnd(player: Player, module: VanuModule)
  /**
   * Message regarding the charging process having failed.
   * @param player player who was carrying the module
   * @param module Vanu module subject to charging
   */
  case class ChargeFailed(player: Player, module: VanuModule)
  /**
   * Message regarding the charging process has succeeded.
   * @param player player who was carrying the module
   * @param module Vanu module subject to charging
   */
  case class ChargeComplete(player: Player, module: VanuModule)
  /**
   * Internal message to report that the subject of a previous Vanu module charging process is no longer protected.
   * @param playerName player who is no longer protected
   */
  private case class ExpiredInteractionProtection(playerName: String)
}

class VanuModuleBeamControl(beam: VanuModuleBeam) extends Actor {
  /** Accidents happen */
  private lazy val cachedBeamDamageReason = VanuModuleBeamReason(beam)
  /** Which player is currently being charged. */
  private var subjectOfCharging: Option[Player] = None
  /** Which players,
   * having previously interacted with the beam as part of a Vanu module charging process,
   * are still protected and for how long. */
  private val safeInteractionCooldowns: mutable.HashMap[String, Cancellable] = new mutable.HashMap()

  override def postStop(): Unit = {
    super.postStop()
    RemoveUser()
    safeInteractionCooldowns.foreach { case (_, event) => event.cancel() }
    safeInteractionCooldowns.clear()
  }

  private val protectedBehavior: Receive = {
    case CommonMessages.Use(player, _)
      if safeInteractionCooldowns.contains(player.Name) && !subjectOfCharging.contains(player) =>
      //not charging but still protected from redundant interaction while exposed to beam
      RetimeRecontextEvent(
        player.Name,
        VanuModuleBeamControl.ProtectionDuration,
        VanuModuleBeamControl.ExpiredInteractionProtection(player.Name)
      )

    case CommonMessages.Use(player, _)
      if safeInteractionCooldowns.contains(player.Name) =>
      () //still protected from redundant interaction while exposed to beam
  }

  private val notProtectedBehavior: Receive = {
    case CommonMessages.Use(player, _)
      if player.isAlive =>
      //no excuse to be interacting with the beam safely
      player.Actor ! Vitality.Damage(
        DamageInteraction(
          SourceEntry(player),
          cachedBeamDamageReason,
          beam.Position
        ).calculate()
      )

    case VanuModuleBeamControl.ExpiredInteractionProtection(name) =>
      //no longer protected from beam interactions
      HardStopCurrentEvent(name)
  }

  private val startChargingBehavior: Receive = {
    case CommonMessages.Use(player, Some(module: VanuModule))
      if subjectOfCharging.isEmpty &&
        VanuModuleManager.PlayerModuleChargingTests(player, beam, module) =>
      //start charging module
      AddUser(player)
      beam.Zone.LocalEvents ! VanuModuleEnvelope(VanuModuleManager.StartChargingModule(module, beam, player))
      context.become(chargingBehavior)

    //todo bfr imprinting? might be a separate beam
  }

  private val justChargingBehavior: Receive = {
      case CommonMessages.Use(_, _) =>
        //interaction while ongoing charge; protectedBehavior will ensure the appropriate carrier can get to this point
        ()

      case VanuModuleBeamControl.ChargeEnd(player, _) =>
        //stopped charging
        RemoveUser()
        RetimeRecontextEvent(player.Name, VanuModuleBeamControl.ProtectionDuration, VanuModuleBeamControl.ExpiredInteractionProtection(player.Name))
        context.become(beforeChargingBehavior)

      case VanuModuleBeamControl.ChargeFailed(player, _) =>
        //stopped charging
        RemoveUser()
        HardStopCurrentEvent(player.Name)
        context.become(beforeChargingBehavior)

      case VanuModuleBeamControl.ChargeComplete(player, _) =>
        //actually charged module
        RemoveUser()
        RetimeRecontextEvent(player.Name, VanuModuleBeamControl.ProtectionDuration, VanuModuleBeamControl.ExpiredInteractionProtection(player.Name))
        context.become(beforeChargingBehavior)
    }

  private val beforeChargingBehavior: Receive =
    protectedBehavior
      .orElse(startChargingBehavior)
      .orElse(notProtectedBehavior)
      .orElse {
        case _ => ()
      }

  private val chargingBehavior: Receive =
    protectedBehavior
      .orElse(justChargingBehavior)
      .orElse(notProtectedBehavior)
      .orElse {
        case _ => ()
      }

  val receive: Receive = beforeChargingBehavior

  private def AddUser(player: Player): Unit = {
    StopCurrentEvent(player.Name)
    subjectOfCharging = Some(player)
    beam.AddUser(player)
  }

  private def RemoveUser(): Unit = {
    subjectOfCharging.foreach { p =>
      StopCurrentEvent(p.Name)
      subjectOfCharging = None
      beam.RemoveUser(p)
    }
  }

  private def HardStopCurrentEvent(label: String): Unit = {
    safeInteractionCooldowns.remove(label).foreach(_.cancel())
  }

  private def StopCurrentEvent(label: String): Unit = {
    safeInteractionCooldowns.get(label).foreach(_.cancel())
  }

  private def RetimeRecontextEvent(label: String, interval: Long, newMessage: Any): Unit = {
    StopCurrentEvent(label)
    safeInteractionCooldowns.update(
      label,
      context.system.scheduler.scheduleOnce(interval milliseconds, self, newMessage)
    )
  }
}
