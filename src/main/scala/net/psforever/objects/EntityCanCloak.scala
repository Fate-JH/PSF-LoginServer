// Copyright (c) 2026 PSForever
package net.psforever.objects

trait EntityCanCloak {
  private var cloaked: Boolean = false

  def Cloaked: Boolean = cloaked

  def Cloaked_=(cloakState: Boolean): Boolean = {
    cloaked = cloakState
    Cloaked
  }
}
