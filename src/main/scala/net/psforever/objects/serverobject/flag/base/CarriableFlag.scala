// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.objects.serverobject.flag.base

import net.psforever.types.{CavernBenefit, VanuModuleType}

/* All flag categories */

sealed abstract class FlagCategory(val value: String, val description: String)

object FlagCategory {
  /* Lattice Logic Unit */
  case object CaptureFlag extends FlagCategory(value = "CaptureFlag", description = "Flag")
  /* Vanu module */
  case object VanuModule extends FlagCategory(value = "VanuModule", description = "Module")
  /* Related to Vanu modules, but is not a vanu module */
  case object VanuModuleElement extends FlagCategory(value = "VanuModuleElement", description = "")
  /* Monolith unit */
  case object MonolithUnit extends FlagCategory(value = "MonolithUnit", description = "MonolithUnit")
  /* Special event flag */
  case object RabbitBall extends FlagCategory(value = "Ball", description = "Ball")
}

/* All flags and vanu modules specifically */
/**
 * Things that the player can carry that are not stored in the inventory or in holsters.
 */
sealed abstract class CarriableFlag(val value: String, val category: FlagCategory)

/** Special enhancement modules generated in cavern facilities to be installed into above ground facilities. */
abstract class CarriableModule(override val value: String, val module: VanuModuleType, val benefit: CavernBenefit)
  extends CarriableFlag(value, FlagCategory.VanuModule)

object CarriableFlag {
  /** The lattice logic unit (LLU) */
  case object CaptureFlag extends CarriableFlag(value = FlagCategory.CaptureFlag.value, FlagCategory.CaptureFlag)

  /** Not really a module, rather the dais on which a module is installed */
  case object VanuModuleCradle extends CarriableFlag(value = "VanuModuleCradle", FlagCategory.VanuModuleElement)
  /** Shield module (aqua) */
  case object VanuModuleDefender extends CarriableModule(value = "VanuModuleDefender", VanuModuleType.Defender, CavernBenefit.ShieldModule)
  /** Vehicle module (purple) */
  case object VanuModuleVehicle extends CarriableModule(value = "VanuModuleVehicle", VanuModuleType.Vehicle, CavernBenefit.VehicleModule)
  /** Equipment module (blue) */
  case object VanuModuleWeapon extends CarriableModule(value = "VanuModuleWeapon", VanuModuleType.Weapon, CavernBenefit.EquipmentModule)
  /** Pain module (beige) */
  case object VanuModuleBind extends CarriableModule(value = "VanuModuleEnergy", VanuModuleType.Pain, CavernBenefit.PainModule)
  /** Speed module (orange) */
  case object VanuModuleEnergy extends CarriableModule(value = "VanuModulePain", VanuModuleType.Speed, CavernBenefit.SpeedModule)
  /** Healing module (yellow) */
  case object VanuModuleFortifier extends CarriableModule(value = "VanuModuleFortifier", VanuModuleType.Healing, CavernBenefit.HealthModule)

  /** Non-powered (white) */
  case object VanuModuleNonPowered extends CarriableModule(value = "VanuModuleNonPowered", VanuModuleType.NonPowered, CavernBenefit.NamelessBenefit)
  /** invalid (no aura) */
  case object VanuModuleInvalid extends CarriableModule(value = "invalid", VanuModuleType.Invalid, CavernBenefit.NamelessBenefit)

  /** Mysterious MacGuffins tied to the Bending */
  case object MonolithUnit extends CarriableFlag(value = FlagCategory.MonolithUnit.value, FlagCategory.MonolithUnit)

  /** Special event scoring tool pyon~ */
  case object RabbitBall extends CarriableFlag(value = FlagCategory.RabbitBall.value, FlagCategory.RabbitBall)

  private lazy val vanuModules: List[CarriableModule] = List(
    VanuModuleBind, VanuModuleDefender, VanuModuleVehicle, VanuModuleWeapon, VanuModuleEnergy, VanuModuleFortifier
  )
  lazy val values: List[CarriableFlag] = List(
    CaptureFlag, VanuModuleBind, VanuModuleFortifier, MonolithUnit, RabbitBall
  ) ++ vanuModules

  def fromFlagType(flagType: VanuModuleType): Option[CarriableFlag] = {
    vanuModules.find { _.module == flagType }
  }

  def fromCavernBenefit(benefit: CavernBenefit): Option[CarriableModule] = {
    vanuModules.find { _.benefit == benefit }
  }
}

/**
 * All flags have only one type.
 * Some containers can receive only one type, many can receive any type.
 */
trait DesignatedFlagType {
  def ValidFlagType: CarriableFlag

  def DisplayFlagType: CarriableFlag = ValidFlagType
}
