// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.objects

trait EntityCanCloak {
  private var cloaked: Boolean = false

  def Cloaked: Boolean = cloaked

  def Cloaked_=(cloakState: Boolean): Boolean = {
    cloaked = cloakState
    Cloaked
  }
}
