// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.services

import akka.actor.{ActorRef => ClassicActorRef}
import akka.actor.typed.{Behavior, PostStop, SupervisorStrategy}
import akka.actor.typed.receptionist.{Receptionist, ServiceKey}
import akka.actor.typed.scaladsl.{ActorContext, Behaviors, TimerScheduler}
import net.psforever.objects.serverobject.flag.base.CarriableFlag
import net.psforever.util.Config

import scala.concurrent.duration._

private class SubscriberInfo(
                              val id: String,
                              val ref: ClassicActorRef
                            ) {
  var SelectionOffset: Int = 0
  var CurrentModules: Seq[CarriableFlag] = Seq()
}


object VanuModuleRotationService {
  val VanuModuleRotationServiceKey: ServiceKey[Command] =
    ServiceKey[VanuModuleRotationService.Command](id = "vanuModuleRotationService")

  def apply(): Behavior[Command] =
    Behaviors
      .supervise[Command] {
        Behaviors.withTimers { timer =>
          Behaviors.setup { context =>
            context.system.receptionist ! Receptionist.Register(VanuModuleRotationServiceKey, context.self)
            new VanuModuleRotationService(context, timer).start()
        }
      }
    }.onFailure[Exception](SupervisorStrategy.restart)

  sealed trait Command

  final case object RotateAvailability extends Command

  final case class RotationHasOccurred(previous: Seq[CarriableFlag], current: Seq[CarriableFlag])

  final case class WhatCurrentModulesAreAvailable(identifier: String, sendTo: ClassicActorRef) extends Command

  final case class CurrentModulesAvailable(modules: Seq[CarriableFlag])

  final case class KeepUpdated(identifier: String, endpoint: ClassicActorRef) extends Command
}

class VanuModuleRotationService(
                                 context: ActorContext[VanuModuleRotationService.Command],
                                 timer: TimerScheduler[VanuModuleRotationService.Command]
                               ) {
  import VanuModuleRotationService._

  /* use CarriableFlag.VanuModuleInvalid for a partial pause in the rotation schedule */
  private val defaultModuleRotationOrder: Seq[CarriableFlag] = Seq(
    CarriableFlag.VanuModuleInvalid,
    CarriableFlag.VanuModuleWeapon,
    CarriableFlag.VanuModuleVehicle,
    CarriableFlag.VanuModuleFortifier,
    CarriableFlag.VanuModuleBind,
    CarriableFlag.VanuModuleDefender,
    CarriableFlag.VanuModuleEnergy,
    CarriableFlag.VanuModuleWeapon,
    CarriableFlag.VanuModuleVehicle,
    CarriableFlag.VanuModuleFortifier,
    CarriableFlag.VanuModuleInvalid,
    CarriableFlag.VanuModuleBind,
    CarriableFlag.VanuModuleDefender,
    CarriableFlag.VanuModuleEnergy
  )
  private val rotationSample: Int = Config.app.game.caverns.modules.rotationSample
  private var managedSubscribers: Seq[SubscriberInfo] = List()

  def start(): Behavior[VanuModuleRotationService.Command] = {
    timer.startTimerWithFixedDelay(RotateAvailability, RotateAvailability, Config.app.game.caverns.modules.rotationTime milliseconds)

    Behaviors
      .receiveMessage[VanuModuleRotationService.Command] {
        case KeepUpdated(id, endpoint) =>
          val subscriberInfo = new SubscriberInfo(id, endpoint)
          managedSubscribers = managedSubscribers :+ subscriberInfo
          RotateToNextModulesForSubscriber(subscriberInfo)
          endpoint ! CurrentModulesAvailable(subscriberInfo.CurrentModules)
          Behaviors.same

        case WhatCurrentModulesAreAvailable(id, sendTo) =>
          managedSubscribers
            .find(_.id == id)
            .foreach { subscriber =>
              sendTo ! CurrentModulesAvailable(subscriber.CurrentModules)
            }
          Behaviors.same

        case RotateAvailability =>
          managedSubscribers.foreach { subscriber =>
            val previousModules: Seq[CarriableFlag] = subscriber.CurrentModules
            val publishNextModules = RotateToNextModulesForSubscriber(subscriber)
            subscriber.ref ! RotationHasOccurred(previousModules, publishNextModules)
          }
          Behaviors.same
      }
      .receiveSignal {
        case (_, PostStop) =>
          timer.cancelAll()
          Behaviors.same
      }
  }

  private def RotateToNextModulesForSubscriber(subscriber: SubscriberInfo): Seq[CarriableFlag] = {
    val previousOffset: Int = subscriber.SelectionOffset
    val size: Int = defaultModuleRotationOrder.size
    var currentOffset: Int = NextClampedOffsetValue(previousOffset, size, size) //random displacement from starting offset
    val nextModules = if (rotationSample > 0) {
      {
        //first one cannot be invalid
        do {
          currentOffset = NextClampedOffsetValue(currentOffset, size, size)
        }
        while (defaultModuleRotationOrder(currentOffset) != CarriableFlag.VanuModuleInvalid)
        defaultModuleRotationOrder(currentOffset)
      } +: (1 until rotationSample).map { _ =>
        currentOffset = NextClampedOffsetValue(currentOffset, size, size)
        defaultModuleRotationOrder(currentOffset)
      }
    } else {
      currentOffset = 0
      Seq()
    }
    val publishNextModules = nextModules.filterNot(_ == CarriableFlag.VanuModuleInvalid).distinct
    subscriber.SelectionOffset = currentOffset
    subscriber.CurrentModules = publishNextModules
    publishNextModules
  }

  private def NextClampedOffsetValue(currentOffset: Int, span: Int, clamp: Int): Int = {
    val offset = (math.random() * span.toDouble).toInt + 1
    (currentOffset + offset) % clamp
  }
}
