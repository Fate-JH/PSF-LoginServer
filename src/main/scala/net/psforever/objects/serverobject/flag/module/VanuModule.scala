// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.objects.serverobject.flag.module

import net.psforever.objects.serverobject.flag.base.{CarriableFlag, CarriableModule, FlagDefinition, OwnedFlag}
import net.psforever.objects.serverobject.interior.Sidedness
import net.psforever.types.{PlanetSideEmpire, VanuModuleType}

/**
 * The current functional state of a Vanu module.
 * The values of `NonPowered` and `Charged` are fixed and stable states.
 * @param value visual charge state confirmation value,
 *              where `true` is `Charged` and `false` is `NonPowered`;
 *              this allows the state to be used as an alternate state's progress monitor without jeopardizing the visual state
 */
abstract class ModuleChargeState(val value: Boolean)

object ModuleChargeState {
  case object NonPowered extends ModuleChargeState(value = false)
  case object Charged extends ModuleChargeState(value = true)
}

object VanuModule {
  /** When a module timer is set to "off", the value is set to the maximum of a `Long` value.
   * Whether the timer is currently "off" is tested against that value. */
  final val TimerOff: Long = Long.MaxValue

  /**
   * Quickly access the module's type by knowing the module.
   * @param module Vanu module
   * @return module type of the Vanu module
   */
  def GetType(module: VanuModule): VanuModuleType = {
    module.ValidFlagType.asInstanceOf[CarriableModule].module
  }
}

/**
 * A type of flag representing a benefit mechanism spawned in the caverns and brought to the surface's major facilities.
 * @param fDef description of the flag
 * @param validFlagType type of flag
 */
class VanuModule(fDef: FlagDefinition, validFlagType: CarriableFlag)
  extends OwnedFlag(fDef, validFlagType) {
  private var roamingTime: Long = VanuModule.TimerOff
  private var expirationTime: Long = VanuModule.TimerOff

  private var charged: ModuleChargeState = ModuleChargeState.NonPowered

  def Charged: ModuleChargeState = charged

  def Charged_=(chargeState: ModuleChargeState): ModuleChargeState = {
    charged = chargeState
    Charged
  }

  def Charged_=(chargeState: Boolean): ModuleChargeState = {
    if (chargeState) {
      charged = ModuleChargeState.Charged
    } else {
      charged = ModuleChargeState.NonPowered
    }
    Charged
  }

  def FlagFaction: PlanetSideEmpire.Value = super.Faction

  override def Faction: PlanetSideEmpire.Value = Carrier.map(_.Faction).getOrElse(super.Faction)

  override def DisplayFlagType: CarriableFlag = {
    if (Destroyed) {
      CarriableFlag.VanuModuleInvalid
    } else if (charged.value) {
      ValidFlagType
    } else {
      CarriableFlag.VanuModuleNonPowered
    }
  }

  override def WhichSide: Sidedness = Carrier.map(_.WhichSide).getOrElse(super.WhichSide)

  def SetRoamingTime(durationTime: Long): Unit = {
    SetRoamingTime(durationTime, System.currentTimeMillis())
  }

  def SetRoamingTime(durationTime: Long, startTime: Long = System.currentTimeMillis()): Unit = {
    try {
      roamingTime = startTime + durationTime
    } catch {
      case _: Exception =>
        roamingTime = VanuModule.TimerOff
    }
  }

  def isRoamingTimeSet: Boolean = {
    roamingTime < VanuModule.TimerOff
  }

  def GetRoamingTime(): Long = {
    GetRoamingTime(defaultTime = VanuModule.TimerOff)
  }

  def GetRoamingTime(defaultTime: Long): Long = {
    if (Destroyed) {
      0L
    } else if (isRoamingTimeSet) {
      math.max(roamingTime - System.currentTimeMillis(), 0L)
    } else {
      defaultTime
    }
  }

  def SetExpirationTime(durationTime: Long): Unit = {
    SetExpirationTime(durationTime, System.currentTimeMillis())
  }

  def SetExpirationTime(durationTime: Long, startTime: Long): Unit = {
    try {
      expirationTime = startTime + durationTime
    } catch {
      case _: Exception =>
        expirationTime = VanuModule.TimerOff
    }
  }

  def isExpirationDurationSet: Boolean = {
    expirationTime < VanuModule.TimerOff
  }

  def GetRemainingExpirationTime(): Long = {
    GetRemainingExpirationTime(System.currentTimeMillis(), defaultTime = VanuModule.TimerOff)
  }

  def GetRemainingExpirationTime(defaultTime: Long): Long = {
    GetRemainingExpirationTime(System.currentTimeMillis(), defaultTime)
  }

  def GetRemainingExpirationTime(curr: Long, defaultTime: Long): Long = {
    if (Destroyed) {
      0L
    } else if (isExpirationDurationSet) {
      math.max(expirationTime - curr, 0L)
    } else {
      defaultTime
    }
  }
}
