// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.objects.definition.converter

import net.psforever.objects.Default
import net.psforever.objects.serverobject.flag.base.{CarriableFlag, CarriableModule}
import net.psforever.objects.serverobject.flag.module.VanuModule
import net.psforever.packet.game.objectcreate.{CommonFieldData, CommonFieldDataWithPlacement, ConstructorData, PlacementData, VanuModuleCanisterData}
import net.psforever.types.{PlanetSideEmpire, VanuModuleType}

import scala.util.{Success, Try}

object VanuModuleCanisterConverter extends ObjectCreateConverter[VanuModule]() {
  override def ConstructorData(obj: VanuModule): Try[VanuModuleCanisterData] = {
    Success(moduleCanisterData(obj, obj.DisplayFlagType))
  }

  override def DetailedConstructorData(obj: VanuModule): Try[ConstructorData] = {
    val resolvedFlagType = if (obj.Destroyed) {
      CarriableFlag.VanuModuleInvalid
    } else {
      obj.ValidFlagType
    }
    Success(moduleCanisterData(obj, resolvedFlagType))
  }

  private def moduleCanisterData(obj: VanuModule, flagType: CarriableFlag): VanuModuleCanisterData = {
    VanuModuleCanisterData(
      CommonFieldDataWithPlacement(
        PlacementData(obj.Position, obj.Orientation, None),
        CommonFieldData(
          PlanetSideEmpire.NEUTRAL,
          bops = false,
          alternate = obj.Destroyed,
          v1 = false,
          v2 = None,
          jammered = false,
          v5 = None,
          guid = Default.GUID0
        )
      ),
      unk1 = 0L,
      flagType match {
        case cmod: CarriableModule => cmod.module
        case _ => VanuModuleType.Invalid
      },
      unk2 = 0L,
      unk3 = false,
      unk4 = false,
      describe_as_charged = obj.Charged.value,
      unk6 = 0L,
      roaming_time = obj.GetRoamingTime(defaultTime = 0L)
    )
  }
}
