// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.packet.game.objectcreate

import net.psforever.packet.Marshallable
import net.psforever.types.VanuModuleType
import scodec.codecs._
import scodec.{Codec, TransformSyntax}

/**
 * A representation of the Vanu module portion of `ObjectCreateMessage` packet data.
 * This data will help construct a "flag" that originates in a cavern,
 * is transferred to the over-ground zones,
 * then gets installed in these major facilities to confer special benefits upon the lattice-connected facilities.
 * @param data common data
 * @param unk1 na
 * @param module_type kind of module that will be rendered
 * @param unk2 na
 * @param unk3 na
 * @param unk4 na
 * @param describe_as_charged in the timer UI, remove the descriptor "non-powered" when a type of module is named;
 *                            e.g., "non-powered vehicle module" becomes "vehicle module"
 *                            but "non-powered module" remains as "non-powered module"
 * @param unk6 na
 * @param roaming_time time for the timer UI (ms)
 */
final case class VanuModuleCanisterData(
                                         data: CommonFieldDataWithPlacement,
                                         unk1: Long,
                                         module_type: VanuModuleType,
                                         unk2: Long,
                                         unk3: Boolean,
                                         unk4: Boolean,
                                         describe_as_charged: Boolean,
                                         unk6: Long,
                                         roaming_time: Long
                                       ) extends ConstructorData {
  override def bitsize: Long = {
    135L + data.bitsize
  }
}

object VanuModuleCanisterData extends Marshallable[VanuModuleCanisterData] {
  implicit val codec: Codec[VanuModuleCanisterData] = (
    ("data" | CommonFieldDataWithPlacement.codec) ::
      ("unk1" | uint32L) ::
      ("module_type" | VanuModuleType.codec) ::
      ("unk2" | uint32L) ::
      ("unk3" | bool) ::
      ("unk4" | bool) ::
      ("describe_as_charged" | bool) ::
      ("unk6" | uint32L) ::
      ("roaming_time" | uint32L)
    ).as[VanuModuleCanisterData]
}
