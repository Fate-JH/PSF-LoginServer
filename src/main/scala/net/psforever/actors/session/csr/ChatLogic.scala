// Copyright (c) 2024 PSForever
package net.psforever.actors.session.csr

import akka.actor.ActorContext
import net.psforever.actors.session.SessionActor
import net.psforever.actors.session.normal.NormalMode
import net.psforever.actors.session.support.{ChatFunctions, ChatOperations, SessionData}
import net.psforever.actors.zone.BuildingActor
import net.psforever.objects.{GlobalDefinitions, PlanetSideGameObject, Player, Session, TurretDeployable}
import net.psforever.objects.ce.{Deployable, DeployableCategory}
import net.psforever.objects.guid.{GUIDTask, TaskWorkflow}
import net.psforever.objects.serverobject.affinity.FactionAffinity
import net.psforever.objects.serverobject.dome.ForceDomeControl
import net.psforever.objects.serverobject.flag.base.{CarriableFlag, CarriableModule, FlagCategory}
import net.psforever.objects.serverobject.flag.module.{ModuleChargeState, VanuModule, VanuModuleNode}
import net.psforever.objects.serverobject.{CommonMessages, PlanetSideServerObject}
import net.psforever.objects.serverobject.hackable.Hackable
import net.psforever.objects.serverobject.interior.{InteriorAware, Sidedness}
import net.psforever.objects.serverobject.structures.Building
import net.psforever.objects.zones.Zone
import net.psforever.packet.game.packets.{ChatMsg, SetChatFilterMessage}
import net.psforever.services.Service
import net.psforever.services.avatar.AvatarAction
import net.psforever.services.base.envelope.{BundledEnvelope, MessageEnvelope}
import net.psforever.services.base.message.{ObjectDelete, SetEmpire}
import net.psforever.services.chat.{ChatChannel, DefaultChannel, SpectatorChannel, SquadChannel}
import net.psforever.services.local.support.{VanuModuleEnvelope, VanuModuleManager}
import net.psforever.types.ChatMessageType.{CMT_TOGGLESPECTATORMODE, CMT_TOGGLE_GM}
import net.psforever.types.{ChatMessageType, PlanetSideEmpire, Vector3}
import net.psforever.util.Config
import net.psforever.zones.Zones

import scala.util.Success

object ChatLogic {
  def apply(ops: ChatOperations): ChatLogic = {
    new ChatLogic(ops, ops.context)
  }
}

class ChatLogic(val ops: ChatOperations, implicit val context: ActorContext) extends ChatFunctions {
  ops.transitoryCommandEntered match {
    case Some(CMT_TOGGLESPECTATORMODE) =>
      //we are transitioning down from csr spectator mode to normal mode, continue to block transitory messages
      ()
    case _ =>
      //correct player mode
      ops.transitoryCommandEntered = None
  }

  def sessionLogic: SessionData = ops.sessionLogic

  ops.CurrentSpectatorMode = SpectateAsCustomerServiceRepresentativeMode

  private var comms: ChatChannel = DefaultChannel
  private var seeSpectatorsIn: Option[Zone] = None

  def handleChatMsg(message: ChatMsg): Unit = {
    import net.psforever.types.ChatMessageType._
    val isAlive = if (player != null) player.isAlive else false
    (message.messageType, message.recipient.trim, message.contents.trim) match {
      /** Messages starting with ! are custom chat commands */
      case (_, _, contents) if contents.startsWith("!") &&
        customCommandMessages(message, session) => ()

      case (CMT_FLY, recipient, contents) =>
        ops.commandFly(contents, recipient)

      case (CMT_ANONYMOUS, _, _) => ()

      case (CMT_TOGGLE_GM, _, contents) =>
        customCommandModerator(contents)

      case (CMT_CULLWATERMARK, _, contents) =>
        ops.commandWatermark(contents)

      case (CMT_SPEED, _, contents) =>
        ops.commandSpeed(message, contents)

      case (CMT_TOGGLESPECTATORMODE, _, contents) if isAlive =>
        commandToggleSpectatorMode(contents)

      case (CMT_RECALL, _, _) =>
        ops.commandRecall(session)

      case (CMT_INSTANTACTION, _, _) =>
        ops.commandInstantAction(session)

      case (CMT_QUIT, _, _) =>
        ops.commandQuit(session)

      case (CMT_SUICIDE, _, _) =>
        ops.commandSuicide(session)

      case (CMT_DESTROY, _, contents) if contents.matches("\\d+") =>
        ops.commandDestroy(session, message, contents)

      case (CMT_SETBASERESOURCES, _, contents) =>
        ops.commandSetBaseResources(session, contents)

      case (CMT_ZONELOCK, _, contents) =>
        ops.commandZoneLock(contents)

      case (U_CMT_ZONEROTATE, _, _) =>
        ops.commandZoneRotate()

      case (CMT_CAPTUREBASE, _, contents) =>
        ops.commandCaptureBase(session, message, contents)

      case (CMT_SETTIME, _, contents) =>
        ops.commandSetTime(session, contents)

      case (CMT_SETTIMESPEED, _, contents) =>
        ops.commandSetTimeSpeed(session, contents)

      case (CMT_GMBROADCAST | CMT_GMBROADCAST_NC | CMT_GMBROADCAST_VS | CMT_GMBROADCAST_TR, _, _) =>
        ops.commandSendToRecipient(session, message, comms)

      case (CMT_GMTELL, _, _) =>
        ops.commandSend(session, message, comms)

      case (CMT_GMBROADCASTPOPUP, _, _) =>
        ops.commandSendToRecipient(session, message, comms)

      case (CMT_OPEN, _, _) if !player.silenced =>
        ops.commandSendToRecipient(session, message, comms)

      case (CMT_VOICE, _, contents) =>
        ops.commandVoice(session, message, contents, comms)

      case (CMT_TELL, _, _) if !player.silenced =>
        ops.commandTellOrIgnore(session, message, comms)

      case (CMT_BROADCAST, _, _) if !player.silenced =>
        ops.commandSendToRecipient(session, message, comms)

      case (CMT_PLATOON, _, _) if !player.silenced =>
        ops.commandSendToRecipient(session, message, comms)

      case (CMT_COMMAND, _, _) =>
        ops.commandSendToRecipient(session, message, comms)

      case (CMT_NOTE, _, _) =>
        ops.commandSend(session, message, comms)

      case (CMT_SILENCE, _, _) =>
        ops.commandSend(session, message, comms)

      case (CMT_SQUAD, _, _) =>
        ops.commandSquad(session, message, SquadChannel(sessionLogic.squad.squad_guid))

      case (CMT_WHO | CMT_WHO_CSR | CMT_WHO_CR | CMT_WHO_PLATOONLEADERS | CMT_WHO_SQUADLEADERS | CMT_WHO_TEAMS, _, _) =>
        ops.commandWho(session)

      case (CMT_ZONE, _, contents) =>
        ops.commandZone(message, contents)

      case (CMT_WARP, _, contents) =>
        ops.commandWarp(session, message, contents)

      case (CMT_SETBATTLERANK, _, contents) =>
        ops.commandSetBattleRank(session, message, contents)

      case (CMT_SETCOMMANDRANK, _, contents) =>
        ops.commandSetCommandRank(session, message, contents)

      case (CMT_ADDBATTLEEXPERIENCE, _, contents) =>
        ops.commandAddBattleExperience(message, contents)

      case (CMT_ADDCOMMANDEXPERIENCE, _, contents) =>
        ops.commandAddCommandExperience(message, contents)

      case (CMT_TOGGLE_HAT, _, contents) =>
        ops.commandToggleHat(session, message, contents)

      case (CMT_HIDE_HELMET | CMT_TOGGLE_SHADES | CMT_TOGGLE_EARPIECE, _, contents) =>
        ops.commandToggleCosmetics(session, message, contents)

      case (CMT_ADDCERTIFICATION, _, contents) =>
        ops.commandAddCertification(session, message, contents)

      case (CMT_KICK, _, contents) =>
        ops.commandKick(session, message, contents)

      case (CMT_ADD_VANUMODULE, _, contents) =>
        commandAddVanuModule(session, contents)

      case (CMT_REMOVE_VANUMODULE, _, contents) =>
        commandRemoveVanuModule(session, contents)

      case _ =>
        log.warn(s"Unhandled chat message $message")
    }
  }

  def handleChatFilter(pkt: SetChatFilterMessage): Unit = {
    val SetChatFilterMessage(_, _, _) = pkt
  }

  def handleIncomingMessage(message: ChatMsg, fromSession: Session): Unit = {
    import ChatMessageType._
    message.messageType match {
      case CMT_BROADCAST | CMT_SQUAD | CMT_PLATOON | CMT_COMMAND | CMT_NOTE =>
        ops.commandIncomingSendAllIfOnline(session, message)

      case CMT_OPEN =>
        ops.commandIncomingSendToLocalIfOnline(session, fromSession, message)

      case CMT_TELL | U_CMT_TELLFROM |
           CMT_GMOPEN | CMT_GMBROADCAST | CMT_GMBROADCAST_NC | CMT_GMBROADCAST_TR | CMT_GMBROADCAST_VS |
           CMT_GMBROADCASTPOPUP | CMT_GMTELL | U_CMT_GMTELLFROM | UNK_45 | UNK_71 | UNK_227 | UNK_229 =>
        ops.commandIncomingSend(message)

      case CMT_VOICE =>
        ops.commandIncomingVoice(session, fromSession, message)

      case CMT_SILENCE =>
        ops.commandIncomingSilence(session, message)

      case _ =>
        log.warn(s"Unexpected messageType $message")
    }
  }

  private def customCommandMessages(
                                     message: ChatMsg,
                                     session: Session
                                   ): Boolean = {
    val contents = message.contents
    if (contents.startsWith("!")) {
      val (command, params) = ops.cliTokenization(contents.drop(1)) match {
        case a :: b => (a, b)
        case _ => ("", Seq(""))
      }
      command match {
        case "loc" => ops.customCommandLoc(session, message)
        case "suicide" => ops.customCommandSuicide(session)
        case "grenade" => ops.customCommandGrenade(session, log)
        case "macro" => ops.customCommandMacro(session, params)
        case "progress" => ops.customCommandProgress(session, params)
        case "whitetext" => ops.customCommandWhitetext(session, params)
        case "list" => ops.customCommandList(session, params, message)
        case "ntu" => ops.customCommandNtu(session, params)
        case "zonerotate" => ops.customCommandZonerotate(params)
        case "nearby" => ops.customCommandNearby(session)
        case "togglespectators" => customCommandToggleSpectators(params)
        case "showspectators" => customCommandShowSpectators()
        case "hidespectators" => customCommandHideSpectators()
        case "sayspectator" => customCommandSpeakAsSpectator(params, message)
        case "setempire" => customCommandSetEmpire(params)
        case "weaponlock" => customCommandZoneWeaponUnlock(session, params)
        case "forcedome" => customForceDomeCommand(session, params)
        case "setside" => customSetSidedness(session, params)
        case "moduleadd" => customAddVanuModule(session, params)
        case "moduleremove" => customRemoveVanuModule(session, params)
        case "modulerm" => customRemoveVanuModule(session, params)
        case "moduledrop" => customModuleDrop(params)
        case _ =>
          // command was not handled
          sendResponse(
            ChatMsg(
              ChatMessageType.CMT_GMOPEN, // CMT_GMTELL
              message.wideContents,
              "Server",
              s"Unknown command !$command",
              message.note
            )
          )
          true
      }
    } else {
      false
    }
  }

  private def commandToggleSpectatorMode(contents: String): Unit = {
    contents.toLowerCase() match {
      case "on" | "o" | "" if !player.spectator =>
        context.self ! SessionActor.SetMode(SpectateAsCustomerServiceRepresentativeMode)
      case "off" | "of" if player.spectator =>
        context.self ! SessionActor.SetMode(CustomerServiceRepresentativeMode)
      case _ => ()
    }
  }

  private def customCommandModerator(contents: String): Boolean = {
    if (sessionLogic.zoning.maintainInitialGmState) {
      sessionLogic.zoning.maintainInitialGmState = false
      true
    } else {
      ops.transitoryCommandEntered
        .collect {
          case CMT_TOGGLE_GM => true
          case CMT_TOGGLESPECTATORMODE => false
        }
        .getOrElse {
          contents.toLowerCase() match {
            case "off" | "of" if player.spectator =>
              ops.transitoryCommandEntered = Some(CMT_TOGGLESPECTATORMODE)
              context.self ! SessionActor.SetMode(CustomerServiceRepresentativeMode)
              context.self ! SessionActor.SetMode(NormalMode)
              true
            case "off" | "of" =>
              ops.transitoryCommandEntered = Some(CMT_TOGGLE_GM)
              context.self ! SessionActor.SetMode(NormalMode)
              true
            case _ =>
              false
          }
        }
    }
  }

  private def customCommandToggleSpectators(contents: Seq[String]): Boolean = {
    contents
      .headOption
      .map(_.toLowerCase())
      .collect {
        case "on" | "o" | "" if !seeSpectatorsIn.contains(continent) =>
          customCommandShowSpectators()
        case "off" | "of" if seeSpectatorsIn.contains(continent) =>
          customCommandHideSpectators()
        case _ => ()
      }
    true
  }

  private def customCommandShowSpectators(): Boolean = {
    val channel = player.Name
    val events = continent.AvatarEvents
    seeSpectatorsIn = Some(continent)
    events ! Service.Join(s"spectator")
    events ! BundledEnvelope(
      continent
        .AllPlayers
        .filter(_.spectator)
        .map { spectator =>
          val guid = spectator.GUID
          val definition = spectator.Definition
          MessageEnvelope(
            channel,
            guid,
            AvatarAction.LoadPlayer(definition.ObjectId, guid, definition.Packet.ConstructorData(spectator).get, None)
          )
        }
    )
    true
  }

  private def customCommandHideSpectators(): Boolean = {
    val channel = player.Name
    val events = continent.AvatarEvents
    seeSpectatorsIn = None
    events ! Service.Leave("spectator")
    events ! BundledEnvelope(
      continent
        .AllPlayers
        .filter(_.spectator)
        .map { spectator =>
          val guid = spectator.GUID
          MessageEnvelope(channel, guid, ObjectDelete(guid))
        }
    )
    true
  }

  private def customCommandSpeakAsSpectator(params: Seq[String], message: ChatMsg): Boolean = {
    comms = SpectatorChannel
    handleChatMsg(message.copy(contents = params.mkString(" ")))
    comms = DefaultChannel
    true
  }

  private def customCommandSetEmpire(params: Seq[String]): Boolean = {
    var postUsage: Boolean = false
    val (entityOpt, foundFaction) = (params.headOption, params.lift(1)) match {
      case (Some(guid), Some(faction)) if guid.toIntOption.nonEmpty =>
        try {
          (continent.GUID(guid.toInt), PlanetSideEmpire.apply(faction))
        } catch {
          case _: Exception =>
            (None, PlanetSideEmpire.NEUTRAL)
        }
      case (Some(guid), None) if guid.toIntOption.nonEmpty =>
        (continent.GUID(guid.toInt), player.Faction)
      case _ =>
        postUsage = true
        (None, PlanetSideEmpire.NEUTRAL)
    }
    entityOpt
      .collect {
        case f: FactionAffinity if f.Faction != foundFaction && foundFaction != PlanetSideEmpire.NEUTRAL => f
      }
      .collect {
        case o: TurretDeployable
          if o.Definition.DeployCategory == DeployableCategory.FieldTurrets =>
          //remove prior turret and construct new one
          import scala.concurrent.ExecutionContext.Implicits.global
          import scala.concurrent.duration._
          o.Actor ! Deployable.Deconstruct(Some(2.seconds))
          sessionLogic.general.handleDeployObject(
            continent,
            GlobalDefinitions.PortableMannedTurret(foundFaction).Item,
            o.Position,
            o.Orientation,
            o.WhichSide,
            foundFaction
          ).onComplete {
            case Success(obj2) => sendResponse(ChatMsg(ChatMessageType.UNK_227, s"${obj2.GUID.guid}"))
            case _ => ()
          }
          true
        case o: Deployable =>
          o.Faction = foundFaction
          continent.AvatarEvents ! MessageEnvelope(
            continent.id,
            SetEmpire(o.GUID, foundFaction)
          )
          true
        case o: Building =>
          ops.commandCaptureBaseProcessResults(Some(Seq(o)), Some(foundFaction), Some(1))
          true
        case o: PlanetSideServerObject with Hackable =>
          o.Actor ! CommonMessages.Hack(player, o)
          true
        case o: PlanetSideGameObject with FactionAffinity =>
          o.Faction = foundFaction
          continent.AvatarEvents ! MessageEnvelope(
            continent.id,
            SetEmpire(o.GUID, foundFaction)
          )
          true
      }
      .getOrElse {
        if (postUsage) {
          sendResponse(ChatMsg(ChatMessageType.UNK_227, "!setempire guid [faction]"))
        } else if (entityOpt.nonEmpty) {
          sendResponse(ChatMsg(ChatMessageType.UNK_227, "set empire entity not supported"))
        } else {
          sendResponse(ChatMsg(ChatMessageType.UNK_227, "set empire entity not found"))
        }
        true
      }
  }

  def customCommandZoneWeaponUnlock(session: Session, params: Seq[String]): Boolean = {
    val usageMessage: Boolean = params.exists(_.matches("--help")) || params.exists(_.matches("-h"))
    val formattedParams = ops.cliCommaSeparatedParams(params)
    //handle params
    val (zoneList, verifiedZones, factionList, verifiedFactions, stateOpt) = (formattedParams.headOption, formattedParams.lift(1), formattedParams.lift(2)) match {
      case _ if usageMessage =>
        (Nil, Nil, Nil, Nil, None)

      case (None, None, None) =>
        (
          Seq(session.zone.id),
          Seq(session.zone),
          PlanetSideEmpire.values.map(_.toString()).toSeq,
          PlanetSideEmpire.values.toSeq,
          Some(true)
        )

      case (Some(zoneOrFaction), Some(factionOrZone), stateOpt) =>
        val factionOrZoneSplit = factionOrZone.split(",").toSeq
        val zoneOrFactionSplit = zoneOrFaction.split(",").toSeq
        val tryToFactions = factionOrZoneSplit.flatten(s => ops.captureBaseParamFaction(session, Some(s)))
        if (tryToFactions.isEmpty) {
          (
            factionOrZoneSplit,
            customCommandZoneParse(factionOrZoneSplit),
            zoneOrFactionSplit,
            zoneOrFactionSplit.flatten(s => ops.captureBaseParamFaction(session, Some(s))),
            customCommandOnOffStateOrNone(stateOpt)
          )
        } else {
          (
            zoneOrFactionSplit,
            customCommandZoneParse(zoneOrFactionSplit),
            factionOrZoneSplit,
            tryToFactions,
            customCommandOnOffStateOrNone(stateOpt)
          )
        }

      case (Some(zoneOrFaction), stateOpt, None) =>
        val zoneOrFactionSplit = zoneOrFaction.split(",").toSeq
        val tryToFactions = zoneOrFactionSplit.flatten(s => ops.captureBaseParamFaction(session, Some(s)))
        if (tryToFactions.isEmpty) {
          (
            zoneOrFactionSplit,
            customCommandZoneParse(zoneOrFactionSplit),
            PlanetSideEmpire.values.map(_.toString()).toSeq,
            PlanetSideEmpire.values.toSeq,
            customCommandOnOffStateOrNone(stateOpt)
          )
        } else {
          (
            Seq(session.zone.id),
            Seq(session.zone),
            zoneOrFactionSplit,
            tryToFactions,
            customCommandOnOffStateOrNone(stateOpt)
          )
        }

      case (stateOpt, None, None) =>
        (
          Seq(session.zone.id),
          Seq(session.zone),
          PlanetSideEmpire.values.map(_.toString()).toSeq,
          PlanetSideEmpire.values.toSeq,
          customCommandOnOffState(stateOpt)
        )

      case _ =>
        (Nil, Nil, Nil, Nil, None)
    }
    //resolve
    if (usageMessage) {
      sendResponse(ChatMsg(ChatMessageType.UNK_227, "!weaponlock [zone[,...]] [faction[,...]] [o[n]|of[f]]"))
    } else if (zoneList.isEmpty || verifiedZones.isEmpty || zoneList.size != verifiedZones.size) {
      sendResponse(ChatMsg(ChatMessageType.UNK_227, "some zones can not be verified"))
    } else if (factionList.isEmpty || verifiedFactions.isEmpty || factionList.size != verifiedFactions.size) {
      sendResponse(ChatMsg(ChatMessageType.UNK_227, "some factions can not be verified"))
    } else if (stateOpt.isEmpty) {
      sendResponse(ChatMsg(ChatMessageType.UNK_227, "state must be on or off"))
    } else {
      val state = !stateOpt.get
      verifiedZones.foreach { zone =>
        val events = zone.AvatarEvents
        val zoneId = zone.id
        //val reloadZoneMsg = AvatarAction.ReloadZone(zone)
        zone
          .UpdateLiveFireAllowed(state, verifiedFactions)
          .foreach {
            case (_, false, _) => ()
            case (faction, true, _) =>
              //events ! MessageEnvelope(s"$faction", reloadZoneMsg)
          }
      }
    }
    true
  }

  private def customForceDomeCommand(session: Session, contents: Seq[String]): Boolean = {
    //locate force dome
    var postUsageMessage: Boolean = false
    val locatedForceDomesInZone = session.zone.Buildings.values.flatMap(_.ForceDome)
    if (locatedForceDomesInZone.nonEmpty) {
      contents
        .headOption
        .map(_.toLowerCase())
        .collect {
          case "on" | "o" | "" =>
            locatedForceDomesInZone.foreach(_.Actor ! ForceDomeControl.CustomExpand)
          case "off" | "of" =>
            locatedForceDomesInZone.foreach(_.Actor ! ForceDomeControl.CustomCollapse)
          case "protect" =>
            locatedForceDomesInZone.foreach(_.Actor ! ForceDomeControl.ApplyProtection)
          case "normal" =>
            locatedForceDomesInZone.foreach(_.Actor ! ForceDomeControl.NormalBehavior)
          case "purge" =>
            locatedForceDomesInZone.foreach(_.Actor ! ForceDomeControl.Purge)
          case "help" | "usage" =>
            postUsageMessage = true
          case token =>
            sendResponse(ChatMsg(ChatMessageType.UNK_227, s"unknown command - $token"))
            postUsageMessage = true
        }
      if (postUsageMessage) {
        sendResponse(ChatMsg(ChatMessageType.UNK_227, "!forcedome [o[n]|of[f]|protect|normal|purge]"))
      }
    } else {
      //no force domes in zone
      sendResponse(ChatMsg(ChatMessageType.UNK_227, "no capitol force dome(s) detected in zone"))
    }
    true
  }

  private def customSetSidedness(session: Session, contents: Seq[String]): Boolean = {
    var postUsageMessage: Boolean = false
    contents.headOption match {
      case Some(side) if side.matches("i|in|inside") =>
        ops.customSetSidednessOfTarget(session.player, Sidedness.InsideOf)
      case Some(side) if side.matches("o|out|outside") =>
        ops.customSetSidednessOfTarget(session.player, Sidedness.OutsideOf)
      case Some("check") =>
        val whichSide = if (session.player.WhichSide == Sidedness.OutsideOf) {
          "outside"
        } else {
          "inside"
        }
        sendResponse(ChatMsg(ChatMessageType.UNK_227, s"You are $whichSide."))
      case Some("help") | Some("usage") =>
        postUsageMessage = true
      case Some(token) =>
        sendResponse(ChatMsg(ChatMessageType.UNK_227, s"unknown command - $token"))
        postUsageMessage = true
      case None =>
        postUsageMessage = true
    }
    if (postUsageMessage) {
      sendResponse(ChatMsg(ChatMessageType.UNK_227, "!setside i[n[side]]|o[ut[side]]|check"))
    }
    true
  }

  private def commandAddVanuModule(session: Session, contents: String): Boolean = {
    val params = ops.cliTokenization(contents)
    //0.5. early usage message
    var usageMessage: Boolean = params.lift(1) match {
      case Some("help") | Some("usage") => true
      case _ => false
    }
    if (!usageMessage) {
      //1. params
      val moduleTypeOpt = params.headOption.flatMap(commandWhichVanuModule)
      moduleTypeOpt match {
        case Some(flagType) =>
          //2. destination
          val cradleOpt = moduleAddCheckFacilitiesForCradle(facilitiesByLocality(session.zone, player.Position.xy), flagType)
          cradleOpt match {
            case Some(cradle)
              if VanuModuleManager.CradleIsFunctionalStatus(cradle) && cradle.ValidFlagType == flagType =>
              //attempt to activate this spawner
              session.zone.LocalEvents ! VanuModuleEnvelope(VanuModuleManager.TriggerSpawner(cradle))
            case Some(cradle)
              if VanuModuleManager.CradleIsFunctionalStatus(cradle) =>
              //install in cradle
              val module: VanuModule = new VanuModule(GlobalDefinitions.vanu_module, flagType)
              TaskWorkflow.execute(VanuModuleManager.RegistrationBeforeTask(
                session.zone,
                module,
                onVanuModuleSpawnPutInCradle(cradle, player)
              ))
            case Some(_) | None =>
              //warn about inability to find suitable cradle
              sendResponse(ChatMsg(ChatMessageType.UNK_227, "/moduleadd - can not find appropriate Vanu module receptacle"))
          }

        case None =>
          //complain about wrong module type
          sendResponse(ChatMsg(ChatMessageType.UNK_227, "/moduleadd - wrong Vanu module type"))
          usageMessage = true
      }
    }
    //5. print usage message
    if (usageMessage) {
      sendResponse(ChatMsg(ChatMessageType.UNK_227, "@CMT_ADD_VANUMODULE_usage"))
    }
    true
  }

  private def commandRemoveVanuModule(session: Session, contents: String): Boolean = {
    var usageMessage: Boolean = false
    //1. params
    val params = ops.cliTokenization(contents)
    val shouldBeModuleType = params.headOption
    val moduleTypeOpt: Option[CarriableFlag] = shouldBeModuleType match {
      case None | Some("help") | Some("usage") =>
        usageMessage = true
        None
      case Some(moduleType) =>
        commandWhichVanuModule(moduleType)
    }
    moduleTypeOpt match {
      case Some(flagType) =>
        //2. find destination
        val cradleOpt: Option[VanuModuleNode] = moduleRemoveCheckThisFacility(
          facilitiesByLocality(session.zone, player.Position.xy),
          flagType
        )
        //3. complete
        cradleOpt match {
          case Some(cradle) =>
            //successfully remove the Vanu module from its cradle and deconstruct it
            val zone = session.zone
            val events = zone.LocalEvents
            val module = cradle.CurrentFlag.get.asInstanceOf[VanuModule]
            cradle.CurrentFlag = None
            if (cradle.ValidFlagType == CarriableFlag.VanuModuleCradle) {
              cradle.Owner.Actor ! BuildingActor.AmenityStateChange(cradle)
            }
            events ! VanuModuleEnvelope(VanuModuleManager.StopTrackingModule(module))
            events ! MessageEnvelope(zone.id, ObjectDelete(module.GUID))
            TaskWorkflow.execute(GUIDTask.unregisterObject(zone.GUID, module))
          case None
            if player.Carrying == moduleTypeOpt =>
            //user guidance, but not usage
            sendResponse(ChatMsg(ChatMessageType.UNK_227, "/moduleremove - limited to installed modules"))
            sendResponse(ChatMsg(ChatMessageType.UNK_227, "/moduleremove - install module in cradle, or drop it and use command /delete"))
          case None =>
            //warn about inability to find cradle
            sendResponse(ChatMsg(ChatMessageType.UNK_227, "/moduleremove - can not find appropriate occupied Vanu module receptacle"))
        }

      case None if shouldBeModuleType.nonEmpty =>
        //don't assume, raise complaint
        sendResponse(ChatMsg(ChatMessageType.UNK_227, "/moduleremove - can not find Vanu module type to target"))

      case None =>
        usageMessage = true
    }
    if (usageMessage) {
      // borrowed from @CMT_REMOVE_VANUMODULE_usage
      sendResponse(ChatMsg(ChatMessageType.UNK_227, "@CMT_REMOVE_VANUMODULE_usage"))
    }
    true
  }

  private def customAddVanuModule(session: Session, params: Seq[String]): Boolean = {
    //1.1. early usage message
    val (firstOpt, secondOpt) = (params.headOption, params.lift(1))
    var usageMessage: Boolean = (firstOpt, secondOpt) match {
      case (Some("help"), _) | (Some("usage"), _) | (_, Some("help")) | (_, Some("usage")) => true
      case _ => false
    }
    if (!usageMessage) {
      //1.2. params
      val moduleTypeOpt = firstOpt.flatMap(commandWhichVanuModule)
      moduleTypeOpt match {
        case Some(flagType) =>
          //1.2. params
          val (chargedState, destinationOpt): (Boolean, Option[String]) = (params.lift(1), params.lift(2)) match {
            case (None, None) =>
              (false, None)
            case (destOpt, Some(chargedStr))
              if chargedStr.equalsIgnoreCase("charged") =>
              (true, destOpt)
            case (destOpt, Some(_)) =>
              usageMessage = true
              (false, destOpt)
            case (destOpt, None) =>
              (false, destOpt)
            case _ =>
              usageMessage = true
              (false, None)
          }
          //2. destination
          val (lookingForCradle, targetOpt): (Boolean, Option[PlanetSideServerObject]) = destinationOpt match {
            case Some("curr") =>
              //explicitly this facility
              val cradle = moduleAddCheckFacilitiesForCradle(facilitiesByLocality(session.zone, player.Position.xy), flagType)
              (true, cradle)
            case Some("self" | "drop") =>
              //explicitly, either the player holds it, or it's on the ground
              (false, None)
            case Some(name) =>
              //explicitly some facility or another player
              val cradle = moduleAddCheckFacilitiesForCradle(facilitiesByName(session.zone, name), flagType)
                .orElse {
                  continent.AllPlayers
                    .filter(_.Name.equalsIgnoreCase(name))
                    .find { p => p.isAlive && p.Carrying.isEmpty }
                }
              (cradle.exists(!_.isInstanceOf[Player]), cradle)
            case None =>
              //indeterminate, player or facility
              val cradle = moduleAddCheckFacilitiesForCradle(facilitiesByLocality(session.zone, player.Position.xy), flagType)
              (false, cradle)
          }
          //3. deferred creation of module
          lazy val module: VanuModule = if (chargedState) {
            {
              val obj = new VanuModule(GlobalDefinitions.vanu_module, flagType)
              obj.Charged = ModuleChargeState.Charged
              obj
            }
          } else {
            new VanuModule(GlobalDefinitions.vanu_module, flagType)
          }
          //4. complete
          targetOpt match {
            case Some(cradle: VanuModuleNode)
              if VanuModuleManager.CradleIsFunctionalStatus(cradle) && cradle.ValidFlagType == flagType =>
              //attempt to activate this spawner
              session.zone.LocalEvents ! VanuModuleEnvelope(VanuModuleManager.TriggerSpawner(cradle))
            case Some(cradle: VanuModuleNode)
              if VanuModuleManager.CradleIsFunctionalStatus(cradle) =>
              //install in cradle
              TaskWorkflow.execute(VanuModuleManager.RegistrationBeforeTask(
                session.zone,
                module,
                onVanuModuleSpawnPutInCradle(cradle, player)
              ))
            case Some(target: Player) =>
              TaskWorkflow.execute(VanuModuleManager.RegistrationBeforeTask(
                session.zone,
                module,
                onVanuModuleSpawnGiveToPlayer(target)
              ))
            case None
              if destinationOpt.contains("drop") =>
              //drop
              TaskWorkflow.execute(VanuModuleManager.RegistrationBeforeTask(
                session.zone,
                module,
                onVanuModuleSpawn(player)
              ))
            case None
              if destinationOpt.contains("self") =>
              TaskWorkflow.execute(VanuModuleManager.RegistrationBeforeTask(
                session.zone,
                module,
                onVanuModuleSpawnGiveToPlayer(player)
              ))
            case _ if lookingForCradle =>
              //warn about inability to find suitable cradle, give to player
              sendResponse(ChatMsg(ChatMessageType.UNK_227, "!moduleadd - can not find appropriate Vanu module receptacle; player will hold it?"))
              TaskWorkflow.execute(VanuModuleManager.RegistrationBeforeTask(
                session.zone,
                module,
                onVanuModuleSpawnGiveToPlayer(player)
              ))
            case None =>
              sendResponse(ChatMsg(ChatMessageType.UNK_227, s"!moduleadd - $destinationOpt is not a valid destination; dropping it on ground"))
              TaskWorkflow.execute(VanuModuleManager.RegistrationBeforeTask(
                session.zone,
                module,
                onVanuModuleSpawn(player)
              ))
          }
        case None =>
          //complain about wrong module type
          sendResponse(ChatMsg(ChatMessageType.UNK_227, s"!moduleadd - wrong Vanu module type $firstOpt"))
          usageMessage = true
      }
    }
    //5. print usage message
    if (usageMessage) {
      //borrowed from @CMT_ADD_VANUMODULE_usage
      sendResponse(ChatMsg(ChatMessageType.UNK_227, "usage !moduleadd bind|defender|energy|fortifier|vehicle|weapon [<facility>|<player>|curr|self|drop] [charged]"))
    }
    true
  }

  private def customRemoveVanuModule(session: Session, params: Seq[String]): Boolean = {
    var usageMessage: Boolean = false
    //1. params
    val shouldBeModuleType = params.headOption
    val (moduleTypeOpt, destinationOpt): (Option[CarriableFlag], Option[String]) = (shouldBeModuleType, params.lift(1)) match {
      case (Some("help"), _) | (Some("usage"), _) |
           (_, Some("help")) | (_, Some("usage")) =>
        usageMessage = true
        (None, None)
      case (Some(moduleType), None) =>
        (commandWhichVanuModule(moduleType), None)
      case (Some(moduleType), Some("curr")) =>
        (commandWhichVanuModule(moduleType), Some("curr"))
      case (Some(moduleType), destOpt) =>
        (commandWhichVanuModule(moduleType), destOpt)
      case _ =>
        usageMessage = true
        (None, None)
    }
    moduleTypeOpt match {
      case Some(flagType) =>
        //2. find target
        val targetOpt: Option[PlanetSideServerObject] = destinationOpt match {
          case Some("curr") =>
            //explicitly this facility
            moduleRemoveCheckThisFacility(facilitiesByLocality(session.zone, player.Position.xy), flagType)
          case Some(name) =>
            //explicitly some facility or player
            moduleRemoveCheckThisFacility(facilitiesByName(session.zone, name), flagType)
              .orElse {
                continent.AllPlayers
                  .filter(_.Name.equalsIgnoreCase(name))
                  .find { p => p.isAlive && p.Carrying.contains(FlagCategory.VanuModule) }
              }
          case None =>
            //indeterminate facility, but try this facility, or this player
            moduleRemoveCheckThisFacility(facilitiesByLocality(session.zone, player.Position.xy), flagType)
              .orElse {
                continent.AllPlayers
                  .filter(_.Name.equalsIgnoreCase(player.Name))
                  .find { p => p.isAlive && p.Carrying.contains(FlagCategory.VanuModule) }
              }
        }
        //3. complete
        targetOpt match {
          case Some(cradle: VanuModuleNode) =>
            //successfully remove the Vanu module from its cradle and deconstruct it
            val zone = session.zone
            val events = zone.LocalEvents
            val module = cradle.CurrentFlag.get.asInstanceOf[VanuModule]
            cradle.CurrentFlag = None
            if (cradle.ValidFlagType == CarriableFlag.VanuModuleCradle) {
              cradle.Owner.Actor ! BuildingActor.AmenityStateChange(cradle)
            }
            events ! VanuModuleEnvelope(VanuModuleManager.StopTrackingModule(module))
            events ! MessageEnvelope(zone.id, ObjectDelete(module.GUID))
            TaskWorkflow.execute(GUIDTask.unregisterObject(zone.GUID, module))
          case Some(target: Player) =>
            //successfully remove Vanu module from player carrying it
            continent.LocalEvents ! VanuModuleEnvelope(VanuModuleManager.ModuleLostFromPlayersHands(target.Name))
          case Some(_) =>
            sendResponse(ChatMsg(ChatMessageType.UNK_227, "!moduleremove - discovered entity not supported"))
          case None =>
            //warn about inability to find cradle
            sendResponse(ChatMsg(ChatMessageType.UNK_227, "!moduleremove - can not find appropriate occupied Vanu module receptacle"))
        }

      case None
        if shouldBeModuleType.nonEmpty =>
        //don't assume, raise complaint
        sendResponse(ChatMsg(ChatMessageType.UNK_227, "!moduleremove - can not find Vanu module type to target"))

      case None =>
        usageMessage = true
    }
    if (usageMessage) {
      // borrowed from @CMT_REMOVE_VANUMODULE_usage
      sendResponse(ChatMsg(ChatMessageType.UNK_227, "usage !moduleremove bind|defender|energy|fortifier|vehicle|weapon [<facility>|<player>|curr"))
    }
    true
  }

  private def moduleAddCheckFacilitiesForCradle(
                                                 testFacilities: Iterable[Building],
                                                 flagType: CarriableFlag
                                               ): Option[VanuModuleNode] = {
    testFacilities
      .filter(!_.GetCavernBenefitsFromModules().contains(flagType.asInstanceOf[CarriableModule].benefit))
      .flatMap(vanuModuleCradlesWithFlag(_, flagType))
      .collectFirst { case o if o.CurrentFlag.isEmpty => o }
  }

  private def moduleRemoveCheckThisFacility(
                                             testFacilities: Iterable[Building],
                                             flagType: CarriableFlag
                                           ): Option[VanuModuleNode] = {
    testFacilities
      .flatMap(vanuModuleCradlesWithFlag(_, flagType))
      .collectFirst { case o if o.CurrentFlag.exists(_.ValidFlagType == flagType) => o }
  }

  private def customModuleDrop(params: Seq[String]): Boolean = {
    var usageMessage: Boolean = false
    params.headOption match {
      case Some("usage" | "help") =>
        usageMessage = true
      case Some(playerName) =>
        val playerTargets = continent.AllPlayers.filter(_.Name.equalsIgnoreCase(playerName))
        if (playerTargets.isEmpty) {
          sendResponse(ChatMsg(ChatMessageType.UNK_227, s"!moduledrop - player $playerName is not found in zone"))
        } else if (!playerTargets.exists(p => p.Carrying.contains(FlagCategory.VanuModule))) {
          sendResponse(ChatMsg(ChatMessageType.UNK_227, s"!moduledrop - player $playerName not carrying a Vanu module"))
        } else {
          continent.LocalEvents ! VanuModuleEnvelope(VanuModuleManager.DropModuleFromPlayersHands(playerName))
        }
      case None
        if player.Carrying.contains(FlagCategory.VanuModule) =>
        sendResponse(ChatMsg(ChatMessageType.UNK_227, s"Check your keybinds.  You can drop a module without using custom commands."))
        continent.LocalEvents ! VanuModuleEnvelope(VanuModuleManager.DropModuleFromPlayersHands(player.Name))
      case None =>
        usageMessage = true
    }
    if (usageMessage) {
      sendResponse(ChatMsg(ChatMessageType.UNK_227, "usage !moduledrop <player>"))
    }
    true
  }

  private def onVanuModuleSpawn(
                                 target: PlanetSideGameObject with FactionAffinity with InteriorAware
                               )
                               (
                                 thisZone: Zone,
                                 module: VanuModule
                               ): Unit = {
    val events = thisZone.LocalEvents
    val info = Config.app.game.caverns.modules.GetModuleInfo(thisZone.Number, VanuModule.GetType(module).value)
    module.Zone = thisZone
    module.Faction = target.Faction
    module.Position = target.Position
    module.Orientation = Vector3.z(target.Orientation.z)
    module.WhichSide = target.WhichSide
    module.SetRoamingTime(info.roamingTime)
    events ! VanuModuleEnvelope(VanuModuleManager.TrackModuleInZone(module))
    events ! VanuModuleEnvelope(VanuModuleManager.DropModule(module))
  }

  private def onVanuModuleSpawnPutInCradle(
                                            cradle: VanuModuleNode,
                                            player: Player
                                          )
                                          (
                                            thisZone: Zone,
                                            module: VanuModule
                                          ): Unit = {
    module.Charged = ModuleChargeState.Charged //must be charged for cradle
    onVanuModuleSpawn(player)(thisZone, module)
    thisZone.LocalEvents ! VanuModuleEnvelope(VanuModuleManager.InstallModuleIntoCradle(cradle, module, player))
  }

  private def onVanuModuleSpawnGiveToPlayer(
                                             player: Player
                                           )
                                           (
                                             thisZone: Zone,
                                             module: VanuModule
                                           ): Unit = {
    onVanuModuleSpawn(player)(thisZone, module)
    player.Carrying
      .map { flag =>
        sendResponse(ChatMsg(ChatMessageType.UNK_227, s"/moduleadd - player already carrying $flag"))
        flag
      }
      .getOrElse {
        thisZone.LocalEvents ! VanuModuleEnvelope(VanuModuleManager.PickUpModule(module, player))
      }
  }

  private def commandWhichVanuModule(str: String): Option[CarriableFlag] = {
    str match {
      case "bind" => Some(CarriableFlag.VanuModuleBind)
      case "defender" => Some(CarriableFlag.VanuModuleDefender)
      case "energy" => Some(CarriableFlag.VanuModuleEnergy)
      case "fortifier" => Some(CarriableFlag.VanuModuleFortifier)
      case "vehicle" => Some(CarriableFlag.VanuModuleVehicle)
      case "weapon" =>  Some(CarriableFlag.VanuModuleWeapon)
      case _ => None
    }
  }

  private def facilitiesByLocality(zone: Zone, position: Vector3): Iterable[Building] = {
    zone.blockMap
      .sector(position, range = 50f)
      .buildingList
      .filter { building =>
        val soi2 = building.Definition.SOIRadius * building.Definition.SOIRadius
        Vector3.DistanceSquared(building.Position.xy, position) <= soi2
      }
  }

  private def facilitiesByName(zone: Zone, facilityName: String): Iterable[Building] = {
    zone.Buildings.values.find(_.Name.equalsIgnoreCase(facilityName))
  }

  private def vanuModuleCradlesWithFlag(building: Building, target: CarriableFlag): Iterable[VanuModuleNode] = {
    building
      .GetAllModuleReceptacles
      .filter(cradle => cradle.ValidFlagType == target || cradle.ValidFlagType == CarriableFlag.VanuModuleCradle)
  }

  private def customCommandOnOffStateOrNone(stateOpt: Option[String]): Option[Boolean] = {
    stateOpt match {
      case None =>
        Some(true)
      case _ =>
        customCommandOnOffState(stateOpt)
    }
  }

  private def customCommandOnOffState(stateOpt: Option[String]): Option[Boolean] = {
    stateOpt match {
      case Some("o") | Some("on") =>
        Some(false)
      case Some("of") | Some("off") =>
        Some(true)
      case _ =>
        None
    }
  }

  def customCommandZoneParse(potentialZones: Seq[String]): Seq[Zone] = {
    potentialZones.flatten { potentialZone =>
      if (potentialZone.toIntOption.nonEmpty) {
        val xInt = potentialZone.toInt
        Zones.zones.find(_.Number == xInt)
      } else {
        Zones.zones.find(z => z.id.equals(potentialZone))
      }
    }
  }


  override def stop(): Unit = {
    super.stop()
    seeSpectatorsIn.foreach(_ => customCommandHideSpectators())
    seeSpectatorsIn = None
  }
}
