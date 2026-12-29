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

/**
 * Subscriber information retention entity.
 * @param id how the subscriber is known
 * @param ref how the subscriber is contacted, i.e., this is the subscriber
 */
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

  /** All valid Vanu module types. */
  final val UniqueModules: Set[CarriableFlag] = Set(
    CarriableFlag.VanuModuleWeapon,
    CarriableFlag.VanuModuleVehicle,
    CarriableFlag.VanuModuleFortifier,
    CarriableFlag.VanuModuleBind,
    CarriableFlag.VanuModuleDefender,
    CarriableFlag.VanuModuleEnergy,
  )

  sealed trait Command

  /** Trigger message for periodic rotation. */
  final case object RotateAvailability extends Command
  /** Report message for subscribers in regards to the module rotation event. */
  final case class RotationHasOccurred(previous: Seq[CarriableFlag], current: Seq[CarriableFlag])
  /** Report asking about current module availability. */
  final case class WhatCurrentModulesAreAvailable(identifier: String, sendTo: ClassicActorRef) extends Command
  /** Report to subscriber about current module availability. */
  final case class CurrentModulesAvailable(modules: Seq[CarriableFlag])
  /** Associate subscriber information. */
  final case class KeepUpdated(identifier: String, endpoint: ClassicActorRef) extends Command
}

/**
 * Not all vanu modules are available at once,
 * but all Vanu modules change their availability at once.
 * Different subscribers represent the zones in which the modules are to be constructed.
 * @param context Actor context entity
 * @param timer Actor timer reference
 */
class VanuModuleRotationService(
                                 context: ActorContext[VanuModuleRotationService.Command],
                                 timer: TimerScheduler[VanuModuleRotationService.Command]
                               ) {
  import VanuModuleRotationService._

  /** Vanu module rotation selection */
  private val defaultModuleRotationOrder: Seq[CarriableFlag] = Seq(
    /* use CarriableFlag.VanuModuleInvalid for a partial pause in the rotation schedule */
    CarriableFlag.VanuModuleWeapon, CarriableFlag.VanuModuleVehicle, CarriableFlag.VanuModuleFortifier,
    CarriableFlag.VanuModuleBind, CarriableFlag.VanuModuleDefender, CarriableFlag.VanuModuleEnergy,
    CarriableFlag.VanuModuleFortifier, CarriableFlag.VanuModuleWeapon, CarriableFlag.VanuModuleBind,
    CarriableFlag.VanuModuleInvalid,
    CarriableFlag.VanuModuleEnergy, CarriableFlag.VanuModuleVehicle, CarriableFlag.VanuModuleDefender,
    CarriableFlag.VanuModuleWeapon, CarriableFlag.VanuModuleVehicle, CarriableFlag.VanuModuleFortifier,
    CarriableFlag.VanuModuleBind, CarriableFlag.VanuModuleDefender, CarriableFlag.VanuModuleEnergy
  )

  /** How many modules to select during a rotation event. */
  private var rotationSample: Int = 0
  SetSampleSize(min = 0, Config.app.game.caverns.modules.rotationSample, VanuModuleRotationService.UniqueModules.size)
  /**  */
  private var allowBlanks: Boolean= Config.app.game.caverns.modules.allowBlanksInRotation
  /** Subscribers */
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
          val rotationPlan: SubscriberInfo => Seq[CarriableFlag] = ApplyToRotateToNextModulesForSubscriber()
          managedSubscribers.foreach { subscriber =>
            val previousModules: Seq[CarriableFlag] = subscriber.CurrentModules
            val publishNextModules = rotationPlan(subscriber)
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

//  private def SetSampleSize(size: Int): Unit = {
//    SetSampleSize(min = 1, size, VanuModuleRotationService.UniqueModules.size)
//  }
  private def SetSampleSize(min: Int, size: Int, max: Int): Unit = {
    rotationSample = math.max(min, math.min(size, max))
  }

  def SetToAllowBlanks(allow: Boolean): Boolean = {
    if (allowBlanks != allow) {
      managedSubscribers = managedSubscribers.map { sub =>
        sub.SelectionOffset = 0
        sub
      }
    }
    allowBlanks = allow
    allowBlanks
  }

  private def RotateToNextModulesForSubscriber(subscriber: SubscriberInfo): Seq[CarriableFlag] = {
    val moduleSelection = if (allowBlanks) {
      defaultModuleRotationOrder
    } else {
      defaultModuleRotationOrder.filterNot(_ == CarriableFlag.VanuModuleInvalid)
    }
    RotateToNextModulesForSubscriber(subscriber, moduleSelection)
  }

  private def RotateToNextModulesForSubscriber(
                                                info: SubscriberInfo,
                                                list: Seq[CarriableFlag]
                                              ): Seq[CarriableFlag] = {
    val publishNextModules = if (rotationSample == 0) {
      //nothing?
      Seq()
    } else if (rotationSample >= list.size) {
      //sample must include all valid modules due to numbers
      list.filterNot(_ == CarriableFlag.VanuModuleInvalid).distinct
    } else {
      //pseudorandomish
      var offset = info.SelectionOffset
      val size = list.size
      var listOut: Seq[CarriableFlag] = Seq()
      offset = NextClampedOffsetValue(offset, size, size) //random displacement from starting offset
      /*
      Loop explanation:
      Each pass allocates 1 always valid result and the remainder may include valid and invalid results.
      After each pass, it removes invalid results and leaves distinct results.
      If less entries than a full sample size are allow, it passes.
      If not, it starts the selection process over again from the start to fill in the gaps
      and it retains these previous distinct results.
       */
      do {
        listOut = listOut ++ ({
          //first one never invalid
          do {
            offset = NextClampedOffsetValue(offset, size, size)
          } while (list(offset) == CarriableFlag.VanuModuleInvalid)
          list(offset)
        } +: (listOut.size + 1 until rotationSample).map { _ =>
          offset = NextClampedOffsetValue(offset, size, size)
          list(info.SelectionOffset)
        }.filterNot(_ == CarriableFlag.VanuModuleInvalid))
          .distinct
      } while (!allowBlanks && listOut.size < rotationSample)
      info.SelectionOffset = offset
      listOut
    }
    info.CurrentModules = publishNextModules
    publishNextModules
  }

  private def ApplyToRotateToNextModulesForSubscriber(): SubscriberInfo => Seq[CarriableFlag] = {
    val moduleSelection = if (allowBlanks) {
      defaultModuleRotationOrder
    } else {
      defaultModuleRotationOrder.filterNot(_ == CarriableFlag.VanuModuleInvalid)
    }
    ApplyToRotateToNextModulesForSubscriber(moduleSelection)
  }

  private def ApplyToRotateToNextModulesForSubscriber(
                                                       moduleSelection: Seq[CarriableFlag]
                                                     )
                                                     (
                                                       subscriber: SubscriberInfo
                                                     ): Seq[CarriableFlag] = {
    RotateToNextModulesForSubscriber(subscriber, moduleSelection)
  }

  private def NextClampedOffsetValue(currentOffset: Int, span: Int, clamp: Int): Int = {
    val offset = (math.random() * span.toDouble).toInt + 1
    (currentOffset + offset) % clamp
  }
}
