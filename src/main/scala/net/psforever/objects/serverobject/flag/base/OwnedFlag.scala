// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.objects.serverobject.flag.base

import net.psforever.objects.serverobject.interior.TraditionalInteriorAware
import net.psforever.objects.serverobject.structures.Building
import net.psforever.objects.zones.ZoneAware

/**
 * A type of flag that juggles two counts of knowledge of a facility.
 * The "owner" of the flag is the same as the `Owner` of an `Amenity`,
 * but interpreted through the concept of a flag's ability to be carried around.
 * The "target" of the flag is an expression of the facility in which a flag shares a non-"owner" relationship
 * such as where it anticipates installation (lattice logic unit) or where it is currently installed (Vanu module).
 * @param fDef description of the flag
 * @param validFlagType type of flag
 */
class OwnedFlag(private val fDef: FlagDefinition, validFlagType: CarriableFlag)
  extends Flag(fDef, validFlagType)
    with ZoneAware
    with TraditionalInteriorAware {
  private var owner: Building = Building.NoBuilding
  private var target: Building = Building.NoBuilding

  def Owner: Building = owner

  def Owner_=(obj: Building): Building = {
    owner = obj
    Owner
  }

  /**
   * If a facility spawns a flag, that is the flag's `owner`.
   * The target facility is the expectorant destination of the flag while it is been carried or
   * the current installed facility while it is away from it origin (`owner`) facility.
   */
  def Target: Building = target
  def Target_=(newTarget: Building): Building = {
    target = newTarget
    target
  }

  def isInstalled: Boolean = Carrier.isEmpty && Target != Building.NoBuilding
}
