// Copyright (c) 2026 PSForever
package net.psforever.packet.game.packets

import net.psforever.packet.GamePacketOpcode.Type
import net.psforever.packet.{GamePacketOpcode, Marshallable, PlanetSideGamePacket}
import scodec.{Attempt, Codec}
import scodec.bits.BitVector
import scodec.codecs._

/**
 * It is unknown what this packet controls or designates.
 * It can not be confirmed whether or not "modules" means "Vanu modules" either.
 * @param u1 na; normally, 255 (max:255)
 * @param u2 na; normally, 15 (max:63)
 * @param u3 na; normally, 3 (max:7)
 */
final case class ModuleLimitsMessage(
                                      u1: Int,
                                      u2: Int,
                                      u3: Int
                                    ) extends PlanetSideGamePacket {
  type Packet = ModuleLimitsMessage
  def opcode: Type = GamePacketOpcode.ModuleLimitsMessage
  def encode: Attempt[BitVector] = ModuleLimitsMessage.encode(this)
}

object ModuleLimitsMessage extends Marshallable[ModuleLimitsMessage] {
  implicit val codec: Codec[ModuleLimitsMessage] = (
    ("u1" | uint8) ::
      ("u2" | uint(bits = 6)) ::
      ("u3" | uint(bits = 3))
    ).as[ModuleLimitsMessage]
}
