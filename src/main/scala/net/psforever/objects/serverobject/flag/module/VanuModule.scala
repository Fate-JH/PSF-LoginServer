// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.objects.serverobject.flag.module

import net.psforever.objects.serverobject.flag.base.{CarriableFlag, CarriableModule, FlagDefinition, OwnedFlag}
import net.psforever.objects.serverobject.interior.Sidedness
import net.psforever.types.{PlanetSideEmpire, VanuModuleType}

/**
 * The current functional state of a Vanu module.
 * The values of `NonPowered` and `Charged` are fixed and stable states.
 * Until a module is "charged", it is "non-powered" and is seen with a white corona effect visually.
 * After it is charged, it will appear with an appropriately tinted corona pulsation
 * and will identify itself as a "some-kind-of" module.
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
  final val TimerOff: Long = Long.MaxValue

  def GetType(module: VanuModule): VanuModuleType = {
    module.ValidFlagType.asInstanceOf[CarriableModule].module
  }
}

class VanuModule(fDef: FlagDefinition, validFlagType: CarriableFlag)
  extends OwnedFlag(fDef, validFlagType) {
  private var end: Long = VanuModule.TimerOff
  private var expirationEnd: Long = VanuModule.TimerOff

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
      end = startTime + durationTime
    } catch {
      case _: Exception =>
        end = VanuModule.TimerOff
    }
  }

  def isRoamingTimeSet: Boolean = {
    end < VanuModule.TimerOff
  }

  def GetRoamingTime(): Long = {
    GetRoamingTime(defaultTime = VanuModule.TimerOff)
  }

  def GetRoamingTime(defaultTime: Long): Long = {
    if (Destroyed) {
      0L
    } else if (isRoamingTimeSet) {
      math.max(end - System.currentTimeMillis(), 0L)
    } else {
      defaultTime
    }
  }

  def SetExpirationTime(durationTime: Long): Unit = {
    SetExpirationTime(durationTime, System.currentTimeMillis())
  }

  def SetExpirationTime(durationTime: Long, startTime: Long): Unit = {
    try {
      expirationEnd = startTime + durationTime
    } catch {
      case _: Exception =>
        expirationEnd = VanuModule.TimerOff
    }
  }

  def isExpirationDurationSet: Boolean = {
    expirationEnd < VanuModule.TimerOff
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
      math.max(expirationEnd - curr, 0L)
    } else {
      defaultTime
    }
  }
}
