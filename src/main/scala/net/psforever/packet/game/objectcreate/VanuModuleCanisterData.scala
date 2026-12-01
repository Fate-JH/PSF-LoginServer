// Copyright (c) 2026 PSForever
package net.psforever.packet.game.objectcreate

import net.psforever.packet.Marshallable
import net.psforever.types.VanuModuleType
import scodec.codecs._
import scodec.{Codec, TransformSyntax}

final case class VanuModuleCanisterData(
                                         data: CommonFieldDataWithPlacement,
                                         unk1: Long,
                                         module_type: VanuModuleType,
                                         unk2: Long,
                                         unk3: Boolean,
                                         unk4: Boolean,
                                         unk5: Boolean,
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
      ("unk5" | bool) ::
      ("unk6" | uint32L) ::
      ("roaming_time" | uint32L)
    ).as[VanuModuleCanisterData]
}
