// Copyright (c) 2026 PSForever
// SPDX-License-Identifier: AGPL-3.0-or-later
package net.psforever.services.local.support

import akka.actor.typed.receptionist.Receptionist
import akka.actor.typed.scaladsl.adapter.ClassicActorRefOps
import akka.actor.{Actor, ActorContext, ActorRef, Cancellable, Props}
import net.psforever.actors.zone.BuildingActor
import net.psforever.objects.definition.ExoSuitDefinition
import net.psforever.objects.{Default, GlobalDefinitions, Player}
import net.psforever.objects.guid.{GUIDTask, StraightforwardTask, TaskBundle, TaskWorkflow}
import net.psforever.objects.serverobject.beam.{VanuModuleBeam, VanuModuleBeamControl, VanuModuleBeamToken}
import net.psforever.objects.serverobject.damage.Damageable
import net.psforever.objects.serverobject.flag.base.{CarriableFlag, FlagCategory}
import net.psforever.objects.serverobject.flag.module.{ModuleChargeState, VanuModule, VanuModuleNode}
import net.psforever.objects.serverobject.structures.Building
import net.psforever.objects.zones.Zone
import net.psforever.packet.PlanetSideGamePacket
import net.psforever.packet.game.packets.{ChatMsg, GenericObjectActionEnum, ModuleIcon, ObjectAttachMessage, ObjectDetachMessage, PlanetsideAttributeMessage, TriggeredSound, VanuModuleUpdateMessage}
import net.psforever.services.ServiceManager.{Lookup, LookupResult}
import net.psforever.services.base.envelope.{BundledEnvelope, MessageEnvelope}
import net.psforever.services.base.message.{GenericObjectAction, ObjectDelete, PlanetsideAttribute, SelfRespondingEvent, SendResponse}
import net.psforever.services.{ServiceManager, VanuModuleRotationService}
import net.psforever.services.base.{EventServiceSupport, GenericSupportEnvelopeOnly}
import net.psforever.services.local.LocalAction
import net.psforever.services.local.support.module._
import net.psforever.types.{ChatMessageType, PlanetSideEmpire, Vector3}
import net.psforever.util.Config

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.concurrent.duration.DurationInt

case class VanuModuleSupport(zone: Zone)
  extends EventServiceSupport {
  def label: String = "vanuModuleManager"
  def constructor(context: ActorContext): ActorRef = {
    context.actorOf(Props(classOf[VanuModuleManager], zone), name = "VanuModuleManager")
  }
}

final case class VanuModuleEnvelope(supportMessage: VanuModuleManager.Command)
  extends GenericSupportEnvelopeOnly {
  def supportLabel: String = "vanuModuleManager"
}

final case class VanuModuleUpdate(
                                   toZone: Int,
                                   modules: Seq[VanuModuleManager.IconInfo]
                                 ) extends SelfRespondingEvent

object VanuModuleManager {
  type IconInfo = (ModuleIcon, ModuleIconColorLogic, Long, Vector3)

  final val FlagHoverHeight: Vector3 = Vector3.z(value = 1.05f)

  final val GlobalModuleOwnershipCount: scala.collection.concurrent.TrieMap[PlanetSideEmpire.Value, Int] =
    scala.collection.concurrent.TrieMap.from(PlanetSideEmpire.values.map((_, 0)))

  trait Command

  final case class TriggerSpawner(cradle: VanuModuleNode) extends Command

  final case class ModuleSpawnerReady(obj: VanuModuleNode) extends Command

  //final case class ModuleSpawnerUnready(obj: VanuModuleNode) extends Command

  final case class NewModuleInZone(module: VanuModule, player: Player) extends Command

  final case class TrackModuleInZone(module: VanuModule) extends Command

  final case class StopTrackingModule(module: VanuModule) extends Command

  //final case class ModuleLimitReached(module: VanuModule)

  final case class DisplayWhichModules(channel: String) extends Command

  final case class DropModule(flag: VanuModule) extends Command

  final case class DropModuleFromPlayersHands(playerNane: String) extends Command

  final case class PickupModuleFromCradle(spawner: VanuModuleNode, player: Player) extends Command

  final case class PickUpModule(flag: VanuModule, player: Player) extends Command

  final case class StartChargingModule(module: VanuModule, beam: VanuModuleBeam, player: Player) extends Command

  final case class ChargeModule(module: VanuModule) extends Command

  final case class ModuleLost(module: VanuModule) extends Command

  final case class ModuleLostWhileInstalled(module: VanuModule) extends Command

  final case class ModuleLostFromPlayersHands(playerNane: String) extends Command

  final case class ModuleFacilityLost(facility: Building) extends Command

  final case class InstallModuleIntoCradle(cradle: VanuModuleNode, module: VanuModule, player: Player) extends Command

  final case class FreeModuleFromCradle(cradle: VanuModuleNode) extends Command

  private case object PeriodicModuleOperations extends Command

  /**
   * A temporary module charge state intended to visualize an uncharged Vanu module as charged while in its spawn cradle.
   * If the module is removed from the cradle outside of appropriate mechanisms, it will be known.
   */
  private[support] case object Demo extends ModuleChargeState(value = true)
  /**
   * A temporary module state intended to represent an ongoing process -
   * that of transforming a Vanu module from a `NonPowered` charge state to a `Charged` charge state.
   * @param sequence how long the charging process will occur (seconds)
   * @param beam reference to the Vanu module beam used in the charging process
   * @param player reference to the player responsible for the charging process;
   *               will usually be the same as the module's carrier, unless the module is dropped mid-charge
   * @param previousChargeState before starting this charging state, the last charge state
   */
  private[support] case class Charging(
                                        sequence: Int,
                                        beam: VanuModuleBeam,
                                        player: Player,
                                        previousChargeState: ModuleChargeState
                                      ) extends ModuleChargeState(value = false)
  /**
   * A temporary state intended to represent the Vanu module's end of life behavior.
   * @param value visual charge state confirmation value;
   *              in this case, it should be set to carry over the value of the module charge state it is replacing
   * @param soundAlertIn when the next audible indicator of expiration will occur (ticks)
   * @param attempts number of risky actions performed successfully while expired; defaults to 0
   */
  private[support] case class Expiration(
                                          override val value: Boolean,
                                          soundAlertIn: Int,
                                          attempts: Int = 0
                                        ) extends ModuleChargeState(value)

  /* support functions */

  /**
   * For the Vanu modules in a specific zone,
   * create a series of game packets that properly describes the modules
   * and their current relationships and situations in the zone.
   * @see [[ObjectAttachMessage]]
   * @see [[VanuModuleNode.ThatContainsThis]]
   * @param zone zone in which modules are displayed
   * @param channel channel to which to send response
   * @param moduleList Vanu modules
   */
  private def CreateModulesInZone(zone: Zone, channel: String, moduleList: Seq[VanuModule], createPacketFunc: VanuModule => PlanetSideGamePacket): Unit = {
    val outputList = moduleList
      .flatMap { flag =>
        flag.Carrier
          .map(p => ObjectAttachMessage(p.GUID, flag.GUID, Player.SpecialCarrySlot))
          .orElse {
            val results = VanuModuleNode.ThatContainsThis(flag, flag.Target)
            if (results.hasModuleInstalled) {
              results.GetCradle.map(o => ObjectAttachMessage(o.GUID, flag.GUID, 0))
            } else {
              None
            }
          }
          .map(attachPacket => List(createPacketFunc(flag), attachPacket))
          .getOrElse(List(createPacketFunc(flag)))
      }
    if (outputList.nonEmpty) {
      zone.LocalEvents ! MessageEnvelope(channel, SendResponse(outputList))
    }
  }

  /**
   * A functional Vanu module cradle can spawn or accept a Vanu module.
   * @param cradle Vanu module cradle
   * @return `true`, if the cradle is viable;
   *         `false`, otherwise
   */
  def CradleIsFunctionalStatus(cradle: VanuModuleNode): Boolean = {
    val owner = cradle.Owner.asInstanceOf[Building]
    cradle.Faction != PlanetSideEmpire.NEUTRAL &&
      //owner.CaptureTerminal.forall(_.HackedBy.isEmpty) &&
      owner.NtuSource.forall(_.NtuCapacitor > 0f)
  }

  /**
   * Check if the player's current uniform is suitable for carrying around a Vanu module.
   * Display a message in event chat if not.
   * @param zone where the interaction is taking place
   * @param player prospective carrier
   * @return `true`, if the player can carry a Vanu module; `false`, otherwise
   */
  def ExosuitCanCarryModule(zone: Zone, player: Player): Boolean = {
    if (ExoSuitDefinition.Select(player.ExoSuit, player.Faction).CanNotSpecialCarry) {
      //also, @ArmorHas^flag and @VMNoPickupHeavyArmor for hardcoded examples
      zone.LocalEvents ! MessageEnvelope(
        player.Name,
        SendResponse(ChatMsg(ChatMessageType.UNK_227, s"@ReceptacleUserInHeavyArmor")) //actually a generic message
      )
      false
    } else {
      true
    }
  }

  /**
   * To maintain the process of charging an unpowered Vanu module so it may look like a powered module of a certain type,
   * certain criteria involving all parts of the process must be maintained every tick.
   * The carrier must be alive,
   * the module must not be already charged,
   * the module must not be destroyed,
   * the player who the process thinks is the carrier of the module must actually be carrying the module,
   * and the carrier must be within a certain distance of the Vanu module core beam that performs the charging.
   * @param player carrier of the Vanu module
   * @param beam amenity utilized as a medium for charging the Vanu module
   * @param module Vanu module to be charged
   * @return `true`, if the conditions for charging are acceptable for this process tick;
   *         `false`, if the charging process should be aborted
   */
  def PlayerModuleChargingTests(player: Player, beam: VanuModuleBeam, module: VanuModule): Boolean = {
    player.isAlive &&
      !module.Charged.value && !module.Destroyed && module.Carrier.contains(player) &&
      Vector3.DistanceSquared(player.Position.xy, beam.Position.xy) < 2 * math.pow(beam.Definition.UseRadius, 2)
  }

  /**
   * The roaming time is how long the module can remain free from a cradle before it expires.
   * The default should be 15 minutes (900000 milliseconds).
   * If the module has already been at least installed once,
   * it has a known initial installation time,
   * and that will factor into the the ideal roaming time.
   * @param module Vanu module that is going to roam
   * @param suggestedTime recommended time to roam (ms)
   * @return for how long the module may roam unexpired (ms)
   */
  private[support] def GetIdealRoamingTime(module: VanuModule, suggestedTime: Long): Long = {
    if (module.isExpirationDurationSet) {
      math.min(suggestedTime, module.GetRemainingExpirationTime())
    } else {
      suggestedTime
    }
  }

  /**
   * The installation/expiration time is how long the module can exist before it is deconstructed.
   * The default should be 28 hours (100800000 milliseconds) and that is only set once during the first installation.
   * On subsequent installations,
   * if the module is installed while expired,
   * the installation time is set to a minimum of a few minutes, maximum of two hours (7200000).
   * @param module Vanu module that has been installed
   */
  private def SetModuleInstallationTime(zone: Int, module: VanuModule): Unit = {
    val chargeState = module.Charged
    if (chargeState.isInstanceOf[VanuModuleManager.Expiration]) {
      //salvaged expired module
      val VanuModuleManager.Expiration(_, _, attempts) = chargeState
      module.SetExpirationTime(math.max(
        (attempts + 7) * 60000L, /* minimum of a few minutes */
        (module.GetRoamingTime().toDouble * 8d).toLong /* maximum of 2 hours */
      ))
    } else if (!module.isExpirationDurationSet) {
      //only set the first installation; lasts until expiration, or the end of module's life
      val info = Config.app.game.caverns.modules.GetModuleInfo(zone, VanuModule.GetType(module).value)
      module.SetExpirationTime(info.installationTime)
    }
  }

  /**
   * As long as the capitol force dome is active,
   * installed modules are protected from being stolen from their cradles.
   * @param faction allegiance of the player who wants to steal the module
   * @param cradle receptacle where the module is installed
   * @return `true`, if the module will be stolen;
   *         `false`, otherwise
   */
  private def AccessProtectedByCapitolForceDome(faction: PlanetSideEmpire.Value, cradle: VanuModuleNode): Boolean = {
    if (faction != cradle.Faction && cradle.Owner.asInstanceOf[Building].ForceDome.exists(_.Energized)) {
      val zone = cradle.Zone
      zone.LocalEvents ! MessageEnvelope(zone.id, SendResponse(ChatMsg(ChatMessageType.UNK_227, "@VMNoPickupForceDomeActive")))
      false
    } else {
      true
    }
  }

  /**
   * Dispatch a message (regarding Vanu module activity) to everyone in a region of distance.
   * @param zone zone where the message is being sent
   * @param location coordinates from which the message is being sent
   * @param range how far away the recipients can receive the message
   * @param exclude who will never hear the message
   * @param chatMsgString message, to be displayed as a `UNK_227` event
   * @return composed message delivery envelopes
   */
  private def ActionMessageBroadcast(
                                      zone: Zone,
                                      location: Vector3,
                                      range: Float,
                                      exclude: String,
                                      chatMsgString: String
                                    ): List[MessageEnvelope] = {
    val bakedChatMsg = SendResponse(ChatMsg(ChatMessageType.UNK_227, chatMsgString))
    zone
      .blockMap
      .sector(location, range)
      .livePlayerList
      .filterNot(_.Name.equals(exclude))
      .map(target => MessageEnvelope(target.Name, bakedChatMsg))
  }

  /**
   * Common message for picking up modules.
   * @param name player who picked up the module
   * @param faction allegiance of the player
   * @param location where the module was picked up
   * @param flagType what the module looked like
   * @return composed message delivery envelopes
   */
  private[support] def PickUpModuleBroadcast(
                                              zone: Zone,
                                              name: String,
                                              faction: PlanetSideEmpire.Value,
                                              location: Vector3,
                                              flagType: FlagCategory
                                            ): List[MessageEnvelope] = {
    ActionMessageBroadcast(
      zone,
      location,
      range = 25f,
      name,
      chatMsgString = s"@VMPickedUpModule^$name~^$faction~^${flagType.value}"
    )
  }

  /**
   * Common message for dropping modules onto the floor.
   * @param name player who picked up the module
   * @param faction allegiance of the player
   * @param location where the module was picked up
   * @param flagType what the module looked like
   * @return composed message delivery envelopes
   */
  private[support] def DropModuleBroadcast(
                                            zone: Zone,
                                            name: String,
                                            faction: PlanetSideEmpire.Value,
                                            location: Vector3,
                                            flagType: FlagCategory
                                          ): List[MessageEnvelope] = {
    ActionMessageBroadcast(
      zone,
      location,
      range = 50f,
      name,
      chatMsgString = s"@VMDroppedModule^$name~^$faction~^${flagType.value}"
    )
  }

  /**
   * Determine if the given facility has a Vanu module installed, as indicated by its flag type.
   * @param building facility being tested
   * @param flagType flag's indicator
   * @return `true`, if the target facility has the specific flag installed;
   *         `false`, otherwise
   */
  private def FacilityHasModuleBenefit(building: Building, flagType: CarriableFlag): Boolean = {
    FacilitiesHaveModuleBenefit(Seq(building), flagType)
  }

  /**
   * Determine if any of the listed facilities have a Vanu module installed, as indicated by its flag type.
   * @param buildings facilities being tested
   * @param flagType flag's indicator
   * @return `true`, if any of the target facilities have the specific flag installed;
   *         `false`, otherwise
   */
  private def FacilitiesHaveModuleBenefit(buildings: Seq[Building], flagType: CarriableFlag): Boolean = {
    //hint: building.friendlyFunctionalNeighborhood()
    buildings
      .flatMap(_.GetModuleCradles)
      .flatMap(_.CurrentFlag.map(_.ValidFlagType))
      .contains(flagType)
  }

  /* Vanu module interstellar limits functions */

  /**
   * How many modules does a given empire claim as their own, under their control and offering their soldiers benefits?
   * @param faction module-owning empire
   * @return number of Vanu modules this empire claims ownership of
   */
  def NumberOfModulesFactionOwns(faction: PlanetSideEmpire.Value): Int = {
    GlobalModuleOwnershipCount(faction)
  }

  /**
   * Empires have a limited number of Vanu modules they can own on an interstellar scale.
   * If they own the maximum number or modules or have stolen more
   * they can not claim ownership of any more legitimately.
   * @param faction module-owning empire
   * @return `true`, if it can claim ownership to more Vanu modules;
   *         `false`, otherwise
   */
  def FactionCanOwnMoreModules(faction: PlanetSideEmpire.Value): Boolean = {
    GlobalModuleOwnershipCount(faction) < Config.app.game.caverns.modules.maxPerEmpire
  }

  /**
   * An empire can claim ownership of a Vanu module
   * only if they have not yet installed the maximum number of Vanu modules legitimately
   * or as many as they want if that Vanu module was stolen from an enemy faction's cradle.
   * @param faction module-owning empire
   * @param moduleFaction empire the module thinks it belongs to
   * @return `true`, if that empire can claim they own another Vanu module;
   *         `false`, otherwise
   */
  private def TryGiveFactionModuleOwnership(
                                             zone: Zone,
                                             channel: String,
                                             faction: PlanetSideEmpire.Value,
                                             moduleFaction: PlanetSideEmpire.Value
                                           ): Boolean = {
    if (FactionCanOwnMoreModules(faction) || faction != moduleFaction) {
      GlobalModuleOwnershipCount.update(faction, GlobalModuleOwnershipCount(faction) + 1)
      true
    } else {
      val count = GlobalModuleOwnershipCount(faction)
      zone.LocalEvents ! MessageEnvelope(
        channel,
        SendResponse(ChatMsg(ChatMessageType.UNK_227, s"@ReceptacleTooManyInWorld^$faction~^$count"))
      ) //"The [] already has [] Modules installed in bases.  You have to steal ..."
      false
    }
  }

  private def GiveFactionModuleOwnership(faction: PlanetSideEmpire.Value): Boolean = {
    GlobalModuleOwnershipCount.update(faction, GlobalModuleOwnershipCount(faction) + 1)
    true
  }

  /**
   * An empire can always give up claims of ownership of a Vanu module.
   * @param faction module-owning empire
   */
  private[support] def RemoveModuleFromFactionOwnership(faction: PlanetSideEmpire.Value): Unit = {
    val updatedCount = math.max(GlobalModuleOwnershipCount(faction) - 1, 0)
    GlobalModuleOwnershipCount.update(faction, updatedCount)
  }

  /**
   * Register a Vanu module for a globally unique identifier and
   * if that registration succeeds
   * perform a canned action upon the newly spawned module.
   * @param zone zone in which the module will be registered
   * @param module Vanu module
   * @param behavior action that is performed upon the Vanu module once it is registered
   * @param extraContext how to describe what the extra action on the registered Vanu module;
   *                     a leading space or leading punctuation mark for formatting is recommended
   * @return compiled registration then action tasking
   */
  def RegistrationBeforeTask(
                                                zone: Zone,
                                                module: VanuModule,
                                                behavior: (Zone, VanuModule) => Unit,
                                                extraContext: String = ""
                                              ): TaskBundle = {
    TaskBundle(
      new StraightforwardTask() {
        private val localFlag = module
        private val localZone = zone
        private val localFunc = behavior

        override def description(): String = s"register a ${module.ValidFlagType} Vanu module$extraContext"

        def action(): Future[Any] = {
          localFunc(localZone, localFlag)
          Future(true)
        }
      },
      List(GUIDTask.registerObject(zone.GUID, module))
    )
  }
}

/**
 * Central authority script that controls the lifecycle of Vanu modules for  particular zone.<br>
 * <br>
 * The manager is not draconic.
 * It will not look at some independent Vanu module in the world and treat it like a foreign concept.
 * If such an independent Vanu module existed in the game world,
 * it could easily be associated with the players who would carry it,
 * with the receptacles that would have the module installed in it,
 * and be picked up and put down, all working just fine.
 * Most of the routine functionality of the modules are designed in a purely transactional sort of way
 * where no being formally associated with the manager does not mean the manager won't sort it fairly.
 * The manager's biggest purposes that actually require formal acknowledgment of the modules
 * (which has to be activated, that is, opted-in)
 * involve the Vanu module lifecycle
 * and the display of Vanu module icons on the continental maps.
 * In a sense, however, the management of Vanu module icons is merely facilitated delivery by the manager.
 * The majority of its presentation is operated by the client UI
 * through the use of a `VanuModuleUpdateMessage` packet.
 * It's the Vanu module lifecycle that is whole controlled through the manager.<br>
 * <br>
 * <h2>VANU MODULE LIFECYCLE</h2>
 * The lifecycle of the Vanu module is facilitated through this manager via three or four mechanisms,
 * three of them being internal module flags and timers.
 * A much more global script than even the manager causes rotation of the modules,
 * a concatenation of the beginning and end of a module's existence.
 * The module's charged state defines how the manager interacts with it and where in the lifecycle the module is positioned.
 * Two timers on the module use its charged state as context as how to interpret that charged state
 * and bind one state transitioning to the next.<br>
 * <br>
 * <h3>DEMO</h3>
 * All modules start as constructed in their appropriate spawners during a module rotation event.
 * The modules are marked as DEMO which means they ar to be seen as CHARGED, even when really non-powered.
 * The phase only lasts as long as the module is installed in this cradle and is changed upon removal.
 * If the module is not removed from the spawning cradle before the next module rotation event,
 * it will be deconstructed quietly.<br>
 * <br>
 * <h3>NONPOWERED</h3>
 * Once a player removes it from the spawning cradle and is holding it,
 * the module will be switched from being DEMO to be NONPOWERED.
 * The module is assigned a roaming timer that determines how long it can survive outside of a cradle in the caverns.
 * If a NONPOWERED module attempts to be removed from the cavern, it will be quietly deconstructed in a denied transfer.<br>
 * <br>
 * <h3>EXPIRATION</h3>
 * If allowed to persist outside of a cradle long enough, the module will switch from a NONPOWERED state to an EXPIRATION state.
 * The expiration timer will be set and the module will beep periodically, indicating the EXPIRATION status.
 * At this point, various actions that can be performed on the module have a chance of causing the module to explode.
 * While the explosion is on an inevitable timer,
 * the chance of the module exploding before that increases the closer the timer is to zero
 * and the number of attempted risky actions that did not cause the module to explode.
 * Damageable things near the module will be damaged in the explosion, of course, with players dying from it.<br>
 * <br>
 * <h3>CHARGING, CHARGED</h3>
 * Taking the module to a staple of the cavern zone in which they are typically spawned - the cavern core beam -
 * starts a smaller loop process that transforms a NONPOWERED state module or an EXPIRATION state module to CHARGING.
 * After a time, the module will transition from the CHARGING state to a CHARGED state.
 * The CHARGED module continues to use whatever roaming time remains on its clock while it stays in the same cavern.
 * It can switch zones safely in this state,
 * and if it is removed from the cavern in this state,
 * then the roaming time is set to a fully renewed countdown.<br>
 * <br>
 * If an EXPIRATION state module transitions to CHARGED through the aforementioned process,
 * it will continue to use the abbreviated EXPIRATION roaming time until it is transported out of the spawning zone.
 * It will transition back into a renewed EXPIRATION state if that timer expires;
 * but, as it has already been CHARGED once, it can not undergo the charging process a second time.<br>
 * <br>
 * <h3>INSTALLED</h3>
 * Once the module has escaped the spawning cavern,
 * it must be taken to a major facility where it is to be installed into an available module receptacle in the lobby.
 * The first time the module is installed, it is assigned a maximum installation time and its roaming time is disabled.
 * It will now grant cavern benefits to that major facility and all lattice-connected major facilities.
 * It will not regain roaming time unless it is removed again from the cradle.
 * Every subsequent cradle installation reuses that same ongoing installation expiration timer,
 * giving the module a maximum lifespan from this point on.
 * It will not lose installation expiration time unless it transitions to EXPIRATION due to roaming.<br>
 * <br>
 * <h3>END</h3>
 * As mentioned above, a module will end its existence in one of two ways as per its lifecycle.
 * After being installed for too long, the module will deconstruct quietly.
 * After being uninstalled for too long, the module will explode violently.
 * @param zone zone in which these recognized Vanu modules are processed
 */
class VanuModuleManager(zone: Zone) extends Actor {
  import VanuModuleManager._

  private val log = org.log4s.getLogger(s"${zone.id}-VanuModuleManager")

  /** list of Vanu module spawners */
  private var cradles: Seq[VanuModuleNode] = Seq()
  /** list of Vanu modules whose lifecycle is managed by this zone */
  private var trackedModules: Seq[VanuModule] = Seq()
  /** self-messaging timer for the Vanu module lifecycle */
  private var vanuModuleUpdateTimer: Cancellable = Default.Cancellable
  /** system event bus for sending Vanu module icon updates */
  private var galaxyService: ActorRef = Default.Actor

  /** Display the module in cases where a carrier may be present */
  private var displayModuleLogic: ModuleDisplayLogic = NormalDisplayLogic

  override def preStart(): Unit = {
    super.preStart()
    ChangeModuleDisplayMode(Config.app.game.caverns.modules.moduleDisplayMode)
    ServiceManager.serviceManager ! Lookup("galaxy")
  }

  /**
   * The module display mode mainly manages how Vanu modules are rendered as either in-game entities and map icons.
   * Changing the mode will adjust how modules are displayed as in-game entities whenever they are drawn or redrawn.
   * Map icons for the modules will adjust to mode changes almost immediately.
   * @param token string that describes the available modes
   */
  private def ChangeModuleDisplayMode(token: String): Unit = {
    displayModuleLogic = token match {
      case "nonpowered" | "unpowered" => NonPoweredDisplayLogic
      case "mask" | "masked" => NonPoweredMaskLogic
      case _ => NormalDisplayLogic
    }
  }

  /* vanu module manager behavior mixins */

  private val addCradlesMixin: Receive = {
    case ModuleSpawnerReady(spawner) =>
      addSpawner(spawner)
  }

  private val addCradlesTestForSpawnerMixin: Receive = {
    case ModuleSpawnerReady(spawner) =>
      addSpawner(spawner)
      if (spawner.ValidFlagType != CarriableFlag.VanuModuleCradle) {
        context.become(standardInteractivityStandBy)
        ServiceManager.receptionist ! Receptionist.Find(
          VanuModuleRotationService.VanuModuleRotationServiceKey,
          context.self.toTyped
        )
      }
  }

  private val setupBehaviorModuleRotationMixin: Receive = {
    case VanuModuleRotationService.VanuModuleRotationServiceKey.Listing(listings) =>
      val manager = listings.head
      manager ! VanuModuleRotationService.KeepUpdated(zone.id, self)
      context.become(standardInteractivityWithSpawners)
  }

  private val spawnersMixin: Receive = {
    case VanuModuleRotationService.CurrentModulesAvailable(currentlyAvailableModules) =>
      cradles
        .filter(o => currentlyAvailableModules.contains(o.ValidFlagType))
        .foreach(trySpawnModuleInCradle)

    case VanuModuleRotationService.RotationHasOccurred(previousModules, currentlyAvailableModules) =>
      rotationHasOccurred(previousModules, currentlyAvailableModules)

    case TriggerSpawner(cradle) =>
      tryToAddAndTriggerSpawner(cradle)
  }

  /* vanu module manager behavior patterns */
  /*
  1. setupBehaviorWaitForGalaxy
  2. LookupResult -> standardInteractivityStandBy
    a. Listing -> standardInteractivityWithSpawners
  3. LookupResult -> standardInteractivityNormalZone
    a. ModuleSpawnerReady -> standardInteractivityStandBy
    b. Listing -> standardInteractivityWithSpawners
   */

  def receive: Receive = setupBehaviorWaitForGalaxy

  private val setupBehaviorWaitForGalaxy: Receive = addCradlesMixin.orElse {
    case LookupResult("galaxy", endpoint) =>
      galaxyService = endpoint
      if (cradles.exists(_.ValidFlagType != CarriableFlag.VanuModuleCradle)) {
        context.become(standardInteractivityStandBy)
        ServiceManager.receptionist ! Receptionist.Find(
          VanuModuleRotationService.VanuModuleRotationServiceKey,
          context.self.toTyped
        )
      } else {
        context.become(standardInteractivityNormalZone)
      }

    case _ => ()
  }

  private val standardInteractivity: Receive = {
    case NewModuleInZone(module, host) =>
      newModuleInZone(module, host)

    case TrackModuleInZone(module) =>
      trackModule(module)

    case StopTrackingModule(module) =>
      untrackModule(module)

    case DisplayWhichModules(channel) =>
      CreateModulesInZone(zone, channel, trackedModules.filterNot(_.Destroyed), displayModuleLogic.CreatePacket)

    case PeriodicModuleOperations =>
      periodicModuleOperations()

    case PickupModuleFromCradle(spawner, player) =>
      pickupModuleFromCradle(spawner, player)

    case DropModule(flag) =>
      dropModule(flag)

    case DropModuleFromPlayersHands(playerName) =>
      findTrackedModuleInPlayersHands(playerName).foreach(dropModule)

    case PickUpModule(flag, player) =>
      pickUpModule(flag, player)

    case StartChargingModule(module, beam, player) =>
      startChargingModule(module, beam, player)

    case ChargeModule(flag) =>
      chargeModule(flag)

    case InstallModuleIntoCradle(cradle, flag, player) =>
      installModuleIntoCradle(flag, cradle, player)

    case ModuleLost(flag) =>
      startModuleCleanup(flag)

    case ModuleLostWhileInstalled(module) =>
      moduleLostWhileInstalled(module)

    case ModuleLostFromPlayersHands(playerName) =>
      findTrackedModuleInPlayersHands(playerName).foreach(startModuleCleanup)

    case ModuleFacilityLost(facility) =>
      moduleFacilityLost(facility)

    case FreeModuleFromCradle(cradle) =>
      freeModuleFromCradle(cradle)

    case _ => ()
  }

  private val standardInteractivityNormalZone: Receive =
    addCradlesTestForSpawnerMixin
      .orElse(standardInteractivity)

  private val standardInteractivityStandBy: Receive =
    addCradlesMixin
      .orElse(setupBehaviorModuleRotationMixin)
      .orElse(standardInteractivity)

  private val standardInteractivityWithSpawners: Receive =
    addCradlesMixin
      .orElse(spawnersMixin)
      .orElse(standardInteractivity)

  /* vanu module receptacle support */

  /**
   * A Vanu module spawner is being introduced to this manager.
   * If there is a module already in the spawning receptacle, track it.
   * @param spawner Vanu module receptacle
   */
  private def addSpawner(spawner: VanuModuleNode): Unit = {
    val spawnerGuid = spawner.GUID
    cradles
      .find(_.GUID == spawnerGuid)
      .getOrElse {
        log.debug(s"added spawner #${spawnerGuid.guid}")
        cradles = cradles :+ spawner
        spawner.CurrentFlag.collect { case o: VanuModule => trackModule(o) }
      }
  }

//  /**
//   * A Vanu module spawner is asked to be forgotten by this manager.
//   * If there is a module in the spawning receptacle at the time, stop tracking it.
//   * @param spawner Vanu module receptacle
//   */
//  private def removeSpawner(spawner: VanuModuleNode): Unit = {
//    val spawnerGuid = spawner.GUID
//    cradles.indexWhere(_.GUID == spawnerGuid) match {
//      case -1 => ()
//      case index =>
//        log.debug(s"removed spawner #${spawnerGuid.guid}")
//        cradles = cradles.take(index) ++ cradles.drop(index + 1)
//        spawner.CurrentFlag.collect { case o: VanuModule => untrackModule(o) }
//    }
//  }

  /* general vanu module manager support operations, including module lifecycle */

  /**
   * Introduce a Vanu module into the manager's Vanu module lifecycle routine.
   * This will make it respect imposed state changes based on its internal timers and charge flags
   * and it will be displayed as an icon on the continental map.
   * Once there is even a single module to be tracked, start the periodic timer.
   * @param module Vanu module to be included
   * @return always `true`;
   *         either it is a new module to be tracked, or an existing module that is already tracked
   *         corresponds to reasoning of `Boolean` return value from `untrackModule`
   */
  private def trackModule(module: VanuModule): Boolean = {
    trackedModules.indexWhere(flag => module eq flag) match {
      case -1 =>
        trackedModules = trackedModules :+ module
        if (vanuModuleUpdateTimer.isCancelled) {
          //see periodicModuleOperations for where the display timer is cancelled
          vanuModuleUpdateTimer = context.system.scheduler.scheduleAtFixedRate(
            initialDelay = 1000 milliseconds,
            interval = 1000 milliseconds,
            self,
            PeriodicModuleOperations
          )
        }
      case _ => ()
    }
    true
  }

  /**
   * Exclude a Vanu module from the manager's Vanu module lifecycle routine.
   * @param module Vanu module to be included
   * @return `true` if the module was removed;
   *         `false` otherwise
   */
  private def untrackModule(module: VanuModule): Boolean = {
    trackedModules.indexWhere(flag => module eq flag) match {
      case -1 =>
        false
      case index =>
        //see periodicModuleOperations for where the display timer is cancelled
        trackedModules = trackedModules.take(index) ++ trackedModules.drop(index + 1)
        true
    }
  }

  /**
   * Find a tracked module that is being carried by the named player.
   * @param playerName player's name
   * @return module the player is carrying, if any
   */
  private def findTrackedModuleInPlayersHands(playerName: String): Option[VanuModule] = {
    trackedModules.find(_.Carrier.exists(_.Name.equalsIgnoreCase(playerName)))
  }

  /**
   * Periodic behaviors affecting any Vanu module tracked by this manager.
   * This includes the manager's Vanu module lifecycle routine and displaying the modules on the continental map.
   * If there are no modules to be tracked, cancel the periodic timer.
   */
  private def periodicModuleOperations(): Unit = {
    handleModuleLifecycle()
    updateVanuModuleIcons()
    if (trackedModules.isEmpty) {
      vanuModuleUpdateTimer.cancel()
      vanuModuleUpdateTimer = Default.Cancellable
    }
  }

  /**
   * Examine all known Vanu modules in a give zone and determine their current life trajectory or their end-of-life status.
   * This is an expression of the natural course of a module's behaviors.
   * Over-all, there are four independent progressions to the module: charging, expiring, installed, uninstalled.
   * Being uninstalled can lead to either expiring (included change) or charging (external change).
   */
  private def handleModuleLifecycle(): Unit = {
    /*
    This Vanu module lifecycle is imposed upon all tracked modules.
    All phases of the lifecycle are controlled by four internal module flags:
    the timer for roaming,
    the timer for installation/expiration,
    the current charge state,
    and whether or not the module has been `Destroyed`.
    Processes within the greater lifecycle are generally caused by setting the charged state to a specific value
    and one of the timers in such a way that it supports the process.
     */
    trackedModules = trackedModules.flatMap(lifecycleCheckIfCharging)
  }

  /**
   * 1. If the module is charging.<br>
   * 2. The module may be expired?
   */
  private def lifecycleCheckIfCharging(module: VanuModule): Option[VanuModule] = {
    if (module.Charged.isInstanceOf[VanuModuleManager.Charging]) {
      periodicChargingEvent(module)
      Some(module)
    } else {
      lifecycleCheckIfExpired(module)
    }
  }
  /**
   * 1. If the module is expired, which means it is uninstalled.<br>
   * 2. Is the module still roaming?
   */
  private def lifecycleCheckIfExpired(module: VanuModule): Option[VanuModule] = {
    if (module.Charged.isInstanceOf[VanuModuleManager.Expiration]) {
      lifecycleExpiredOutsideOfCradle(module)
    } else {
      lifecycleCheckIfInstalled(module)
    }
  }
  /**
   * 1. The expired module is roaming safely (but it beeps sometimes).<br>
   * 2. Is the module still functional?
   */
  private def lifecycleExpiredOutsideOfCradle(module: VanuModule): Option[VanuModule] = {
    if (module.GetRoamingTime() > 0L) {
      alertToExpiredStatus(module)
      Some(module)
    } else {
      lifecycleExpiredNoLongerFunctional(module)
    }
  }
  /**
   * 1. The module should have probably exploded by now.<br>
   * 2. Cause the module to explode.
   */
  private def lifecycleExpiredNoLongerFunctional(module: VanuModule): Option[VanuModule] = {
    if (module.Destroyed) {
      lifecycleExpiredShouldHaveExploded(module)
    } else {
      explodeModule(module)
      Some(module)
    }
  }
  /**
   * 1. The module may be expired but has more time on the clock.<br>
   * 2. The module stops existing.
   */
  private def lifecycleExpiredShouldHaveExploded(module: VanuModule): Option[VanuModule] = {
    if (module.GetRemainingExpirationTime() > 0L) {
      Some(module)
    } else {
      startModuleCleanup(module)
      None
    }
  }
  /**
   * 1. The module is installed somewhere.<br>
   * 2. The module is roaming in some capacity.
   */
  private def lifecycleCheckIfInstalled(module: VanuModule): Option[VanuModule] = {
    if (module.isInstalled) {
      lifecycleInstallationTime(module)
    } else {
      lifecycleRoaming(module)
    }
  }
  /**
   * 1. The installed module is stable.<br>
   * 2. The installed module has run out of time.
   */
  private def lifecycleInstallationTime(module: VanuModule): Option[VanuModule] = {
    if (module.GetRemainingExpirationTime() > 0L) {
      Some(module)
    } else {
      lifecycleOutOfInstallationTime(module)
    }
  }
  /**
   * 1. The module may be installed over its limit but has bonus time on the clock.<br>
   * 2. The module stops existing.
   */
  private def lifecycleOutOfInstallationTime(module: VanuModule): Option[VanuModule] = {
    if (module.Destroyed) {
      expireTheModule(module)
      Some(module)
    } else {
      startModuleCleanup(module)
      None
    }
  }
  /**
   * The module is roaming, but might have run out of time.
   */
  private def lifecycleRoaming(module: VanuModule): Option[VanuModule] = {
    if (module.GetRoamingTime() <= 0) {
      expireTheRoamingModule(module)
    }
    Some(module)
  }

  /**
   * Charge a Vanu module, usually in a cavern core beam, such that it goes from being unpowered to being charged (powered).
   * Charging a module is its own miniature lifecycle within the over-all module lifecycle.
   * While it is ongoing, timers belonging to the over-all lifecycle of the module are still counting down,
   * but the consequences of those timers will not be visible until the charging process has been exited.
   * The module must be carried by a player to complete this charging lifecycle correctly.
   * @param module Vanu module being charged
   */
  private def periodicChargingEvent(module: VanuModule): Unit = {
    val VanuModuleManager.Charging(sequence, beam, player, previous) = module.Charged
    module.Carrier match {
      case None =>
        //not being carried anymore - stop
        stopChargingModuleBasics(module)
        beam.Actor ! VanuModuleBeamControl.ChargeEnd(player, module)
      case Some(carrier)
        if sequence <= 0 && VanuModuleManager.PlayerModuleChargingTests(carrier, beam, module) =>
        //charge complete
        chargeComplete(module, beam, carrier)
        beam.Actor ! VanuModuleBeamControl.ChargeComplete(carrier, module)
      case Some(carrier)
        if sequence > 0 && VanuModuleManager.PlayerModuleChargingTests(carrier, beam, module) =>
        //continue charging process ...
        module.Charged = VanuModuleManager.Charging(sequence - 1, beam, carrier, previous)
      case Some(player) =>
        //conditions where charge should be stopped (process failed?)
        stopChargingModule(module, player)
        beam.Actor ! VanuModuleBeamControl.ChargeFailed(player, module)
    }
  }

  /**
   * Instruct the Vanu module that it has passed its expiration time.
   * @param module Vanu module to expire
   */
  private def expireTheModule(module: VanuModule): Unit = {
    module.SetRoamingTime(VanuModule.TimerOff)
    module.SetExpirationTime(durationTime = 2000L) //will vanish after this
    module.Destroyed = true //set module to invalid
  }

  /**
   * Instruct the Vanu module that it has passed its expiration time and must promptly explode.
   * Afterward, the module will briefly appear in the zone in an invalid state before being properly deconstructed.
   * @param module Vanu module to explode
   */
  private def explodeModule(module: VanuModule): Unit = {
    expireTheModule(module)
    module.Carrier match {
      case Some(_) =>
        dropModule(module)
      case None =>
        zone.LocalEvents ! MessageEnvelope(zone.id, SendResponse(displayModuleLogic.CreatePacket(module))) //spawn invalid flag that explodes
    }
    Zone.serverSideDamage(
      zone,
      module,
      Zone.explosionDamage(None, module.Position)
    )
  }

  /**
   * When a module is expired, every so often, it will release an alarm jingle that indicates it is expired.
   * If it alarms, you should feel alarmed.
   * @param module Vanu module that beeps
   */
  private def alertToExpiredStatus(module: VanuModule): Unit = {
    val VanuModuleManager.Expiration(state, soundAlertIn, attempts) = module.Charged
    if (soundAlertIn == 0) {
      val info = Config.app.game.caverns.modules.GetModuleInfo(zone.Number, VanuModule.GetType(module).value)
      zone.LocalEvents ! MessageEnvelope(zone.id, LocalAction.TriggerSound(TriggeredSound.ModuleAlarmBeep, module.Position, 15, volume = 1.0f))
      module.Charged = VanuModuleManager.Expiration(state, info.expirationAlarmBeepDelay, attempts)
    } else {
      module.Charged = VanuModuleManager.Expiration(state, soundAlertIn - 1, attempts)
    }
  }

  /**
   * After a Vanu module has roamed long enough outside of a valid receptacle, it will expire, which indicates that it will explode eventually.
   * A remaining roaming time is set and the charge state is set to be expired.
   * It will now beep in warning periodically.
   * @param module Vanu module that has expired
   */
  private def expireTheRoamingModule(module: VanuModule): Unit = {
    val info = Config.app.game.caverns.modules.GetModuleInfo(zone.Number, VanuModule.GetType(module).value)
    val calculatedExplosionTime = (math.random() * (info.maxExpirationTime - info.minExpirationTime)).toLong + info.minExpirationTime
    module.SetRoamingTime(VanuModuleManager.GetIdealRoamingTime(module, calculatedExplosionTime))
    module.SetExpirationTime(VanuModule.TimerOff)
    module.Zone = zone //reset module.Continent
    module.Charged = VanuModuleManager.Expiration(module.Charged.value, info.expirationAlarmBeepDelay)
    displayModuleLogic.OnExpireTheModule(zone, module)
  }

  /**
   * Organize all valid modules in this zone and compose data to be sent to the clients.
   * @see [[net.psforever.actors.session.normal.GalaxyHandlerLogic]]
   * @see [[VanuModuleUpdateMessage]]
   */
  private def updateVanuModuleIcons(): Unit = {
    val (roamingModules, availableModules) = trackedModules.filterNot(_.Destroyed).partition(!_.isInstalled)
//    installed.filter { module =>
//      //only want to see installed Vanu modules that can be collected (just spawned or their facility hacked)
//      VanuModuleNode.ThatContainsThis(module).GetCradle.exists { cradle =>
//        cradle.ValidFlagType != CarriableFlag.VanuModuleCradle || cradle.Owner.asInstanceOf[Building].CaptureTerminalIsHacked
//      }
//    }
    val selectedRoamingModules = roamingModules.take(VanuModuleUpdateMessage.MaximumNumberOfIcons)
    val selectedInstalledModules = availableModules.take(VanuModuleUpdateMessage.MaximumNumberOfIcons - selectedRoamingModules.size)
    displayModuleLogic.CreateVanuModuleIcons(zone, galaxyService, selectedRoamingModules, selectedInstalledModules)
  }

  /* pure support functions */

  /**
   * Every zone has a limit to the number of "roaming" modules that are allowed at one time.
   * A roaming module is one that is not in a Vanu module receptacle.
   * It is in someone's hands or it is on the ground.
   * @return `true`, if more roaming modules can be added;
   *         `false`, otherwise
   */
  private def canHaveMoreRoamingModulesInZone(channel: String): Boolean = {
    val roamingNumber = trackedModules.count(!_.isInstalled)
    if (roamingNumber < zone.Info.moduleRoamingLimit) {
      true
    } else {
      zone.LocalEvents ! MessageEnvelope(channel, SendResponse(ChatMsg(ChatMessageType.UNK_227, s"@ReceptacleTooManyInTransit^$roamingNumber")))
      false
    }
  }

  /**
   * When a Vanu module has expired, certain player actions that manipulate the module are considered "risky".
   * If a they fail a coin toss, with no additional warning, the module will explode.
   * The following actions are considered risky:
   * dropping the module,
   * picking the module up,
   * installing the module in cradle,
   * and transporting the module between zones.
   * @param module Vane module that is a risk
   * @return `true`, if the action is successful;
   *         `false`, if the action is not successful and the module exploded
   */
  private def succeedAtRiskyAction(module: VanuModule): Boolean = {
    if (module.Charged.isInstanceOf[VanuModuleManager.Expiration]) {
      if (!module.Destroyed) {
        succeedAtRiskyActionBasics(module)
      } else {
        false //module is destroyed; technically an invalid state to reach
      }
    } else {
      true //normal action
    }
  }

  /**
   * When a Vanu module has expired, certain player actions that manipulate the module are considered "risky".
   * If a they fail a coin toss, with no additional warning, the module will explode.
   * If the player is attempting to salvage the module by installing it in a receptacle,
   * but only ten seconds remain before the explosion,
   * let them do it without risk of explosion.
   * They probably went through hell just to get there in time.
   * @param module Vane module that is a risk
   * @return `true`, if the action is successful;
   *         `false`, if the action is not successful and the module exploded
   */
  private def succeedAtRiskyInstallation(module: VanuModule): Boolean = {
    val moduleIsDestroyed = module.Destroyed
    if (module.Charged.isInstanceOf[VanuModuleManager.Expiration] && !moduleIsDestroyed) {
      module.GetRoamingTime() < 10000L || succeedAtRiskyActionBasics(module)
    } else if (moduleIsDestroyed) {
      false //module is destroyed; technically an invalid state to reach
    } else {
      true //normal action
    }
  }

  /**
   * When a Vanu module has expired, certain player actions that manipulate the module are considered "risky".
   * If a they fail a coin toss, with no additional warning, the module will explode.
   * If the risky action can be completed without the module exploding,
   * the module produces a warning beep as is mentioned elsewhere.
   * @param module Vane module that is a risk
   * @return `true`, if the action is successful;
   *         `false`, if the action is not successful and the module exploded
   */
  private def succeedAtRiskyActionBasics(module: VanuModule): Boolean = {
    //ready to explode but not yet exploded
    val VanuModuleManager.Expiration(state, beep, attempts) = module.Charged
    val remainingTimeAlive = module.GetRoamingTime().toDouble
    if (math.random() * remainingTimeAlive < 10000d + math.pow(5, attempts + 1)) {
      //explode upon action
      log.info(s"${module.Carrier.map(_.Name).getOrElse("Somebody")} failed to properly handle a Vanu module!")
      explodeModule(module)
      false
    } else {
      //no explosion; survived compromised action
      zone.LocalEvents ! MessageEnvelope(zone.id, LocalAction.TriggerSound(TriggeredSound.ModuleAlarmBeep, module.Position, 15, volume = 1.0f))
      module.Charged = VanuModuleManager.Expiration(state, beep, attempts + 1)
      module.SetRoamingTime(remainingTimeAlive.toLong - attempts.toLong * 1000L)
      true
    }
  }

  /* vanu module action handling */

  /**
   * Explicitly cycle which module spawners are active.
   * If the spawner for a certain type of module is cradling a Vanu module and is listed as a "stop",
   * then attempt to deconstruct that Vanu module.
   * If the spawner for a certain type of module is cradling a Vanu module and is listed as a "start",
   * then attempt to spawn that Vanu module.
   * If the spawner for a certain type of module is cradling a Vanu module and
   * is listed as both "stop" and "start", i.e., in both categories,
   * then attempt to deconstruct that Vanu module and then spawn a new Vanu module of that type.
   * @see [[VanuModuleRotationService]]
   * @param stopModules module types that should be active now
   * @param startModules module types that should be activated if they are not
   */
  private def rotationHasOccurred(stopModules: Seq[CarriableFlag], startModules: Seq[CarriableFlag]): Unit = {
    log.debug(s"module rotation to ${startModules.mkString(", ")}")
    val stopModuleSet = stopModules.toSet
    val startModuleSet = startModules.toSet
    val stopAndStartModules = stopModuleSet.intersect(startModuleSet)
    val modulesToActivate = startModuleSet.diff(stopModuleSet) ++ stopAndStartModules
    val modulesToClear = stopModuleSet.diff(modulesToActivate) ++ stopAndStartModules
    cradles
      .filter(o => modulesToClear.contains(o.ValidFlagType))
      .foreach(tryDespawnModuleAssociatedWithCradle)
    cradles
      .filter(o => modulesToActivate.contains(o.ValidFlagType))
      .foreach(trySpawnModuleInCradle)
  }

  /**
   * Outside of the usual rotation of Vanu modules imposed by the scheduling mechanism,
   * uniquely identify and process this give Vanu module receptacle and attempt to spawn a module.
   * This can only be done on a module receptacle that defines a particular type of module.
   * @param cradle storage receptacle for the Vanu module;
   *               may or may not already be known by this manager
   */
  private def tryToAddAndTriggerSpawner(cradle: VanuModuleNode): Unit = {
    if (cradle.ValidFlagType != CarriableFlag.VanuModuleCradle) {
      addSpawner(cradle)
      trySpawnModuleInCradle(cradle)
    }
  }

  /**
   * A Vanu module, having previously been installed in a receptacle, is collected by a player to be carried around.
   * Used for both virgin Vanu modules removed from spawners
   * and properly charged Vanu modules removed from installation cradles.
   * When removed from its receptacle, the Vanu module will count as "roaming"
   * and will persist for a roaming time allowance (part of the module lifecycle).
   * If the module receptacle is not a spawning cradle,
   * the module will no longer be considered owned by the faction that owns the receptacle.
   * @param cradle storage receptacle for the Vanu module;
   *               the said Vanu module is already installed in the cradle
   * @param player player that will carry the Vanu module after it has been collected
   */
  private def pickupModuleFromCradle(cradle: VanuModuleNode, player: Player): Unit = {
    cradle.CurrentFlag match {
      case Some(module: VanuModule)
        if AccessProtectedByCapitolForceDome(player.Faction, cradle) &&
          ExosuitCanCarryModule(zone, player) &&
          canHaveMoreRoamingModulesInZone(player.Name) =>
        val flagType = module.ValidFlagType
        val flagCategory = flagType.category
        val info = Config.app.game.caverns.modules.GetModuleInfo(zone.Number, VanuModule.GetType(module).value)
        module.SetRoamingTime(VanuModuleManager.GetIdealRoamingTime(module, info.roamingTimeNonpowered))
        module.Carrier = Some(player)
        module.WhichSide = player.WhichSide
        module.Target = Building.NoBuilding
        if (module.Charged == VanuModuleManager.Demo) {
          module.Charged = ModuleChargeState.NonPowered
        }
        player.Carrying = Some(flagCategory)
        cradle.CurrentFlag = None
        if (cradle.ValidFlagType != flagType) {
          VanuModuleManager.RemoveModuleFromFactionOwnership(cradle.Faction)
        }
        displayModuleLogic.OnPickupModuleFromCradle(zone, module, cradle, player)
        log.info(s"${player.Name} has taken a ${module.Charged} module fromm the ${cradle.DisplayFlagType} receptacle.")
      case _ => ()
    }
  }

  /**
   * If a carrier is transporting a Vanu module, they may place in on the ground at their feet.
   * (It will actually hover above the ground at about chest height.)
   * No change to any timers or the operational status of the module happens.
   * This counts as a "risky action".
   * @param module Vanu module to be dropped;
   *               some player is already swerving as the carrier for the said module
   */
  private def dropModule(module: VanuModule): Unit = {
    val zoneid = zone.id
    module.Carrier match {
      case Some(player)
        if succeedAtRiskyAction(module) =>
        log.info(s"${player.Name} has put a ${module.DisplayFlagType} module on the ground.")
        dropModuleInPlayerHands(zoneid, module, player)

      case _ =>
        dropModuleIndependently(zoneid, module)
    }
  }

  /**
   * If a carrier is transporting a Vanu module, they may place in on the ground at their feet.
   * @param zoneid channel name in which the module is being dropped
   * @param module Vanu module to be dropped
   * @param player who is carrying the module
   */
  private def dropModuleInPlayerHands(zoneid: String, module: VanuModule, player: Player): Unit = {
    val flagGuid = module.GUID
    val playerName = player.Name
    val playerPosition = player.Position
    val flagPosition = playerPosition + FlagHoverHeight
    val flagOrientation = Vector3.z(player.Orientation.z)
    module.Position = flagPosition
    module.Orientation = flagOrientation
    module.WhichSide = player.WhichSide
    module.Carrier = None
    player.Carrying = None
    zone.LocalEvents ! BundledEnvelope(Seq(
      MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModuleDrop, playerPosition, 15, volume = 0.8f)),
      MessageEnvelope(zoneid, SendResponse(ObjectDetachMessage(player.GUID, flagGuid, flagPosition, 0, 0, flagOrientation.z))),
      MessageEnvelope(playerName, LocalAction.PlayerDropsFlag(flagGuid))
    ) ++ DropModuleBroadcast(zone, playerName, player.Faction, playerPosition, module.ValidFlagType.category))
  }

  /**
   * The Vanu module will appear on the ground at a specific position.
   * @param zoneid channel name in which the module is being dropped
   * @param module Vanu module to be dropped
   */
  private def dropModuleIndependently(zoneid: String, module: VanuModule): Unit = {
    val flagPosition = module.Position + FlagHoverHeight
    module.Position = flagPosition
    zone.LocalEvents ! BundledEnvelope(Seq(
      MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModuleDrop, flagPosition, 15, volume = 0.8f)),
      MessageEnvelope(zoneid, SendResponse(displayModuleLogic.CreatePacket(module)))
    ))
  }

  /**
   * A Vanu module, having previously been dropped on the ground, is collected by a player to be carried around.
   * No change to any timers or the operational status of the module happens.
   * This counts as a "risky action".
   * @param module Vanu module found dropped on the ground
   * @param player player who would be the carrier for the Vanu module
   */
  private def pickUpModule(module: VanuModule, player: Player): Unit = {
    module.Carrier match {
      case None
        if ExosuitCanCarryModule(zone, player) && succeedAtRiskyAction(module) =>
        val flagCategory = module.ValidFlagType.category
        module.Carrier = Some(player)
        player.Carrying = Some(flagCategory)
        displayModuleLogic.OnPickUpModule(zone, module, player)
        log.info(s"${player.Name} has collected a ${module.DisplayFlagType.value} module from off the ground.")
      case _ => ()
    }
  }

  /**
   * The start of the process of transforming an unpowered Vanu module into a charged (powered) Vanu Module.
   * The initial charge state of the module is retained but is never polled.
   * As long as it is part of the normal Vanu module lifecycle,
   * the temporary change in module charge state should suspend the normal timer module state resolution,
   * e.g., a roaming Vanu module that should expire will not expire unless the charging process fails.
   * @param module Vanu module to be charged
   * @param beam Vanu module core beam that is involved in the charge process
   * @param player player overseeing the Vanu module charge process;
   *               in general, should be the player who is currently carrying the module
   */
  private def startChargingModule(module: VanuModule, beam: VanuModuleBeam, player: Player): Unit = {
    log.info(s"${player.Name} has started charging a non-powered module.")
    zone.LocalEvents ! MessageEnvelope(zone.id, PlanetsideAttribute(player.GUID, 73, 1)) //charging pose and progress UI
    //it takes 60 second to charge a module; we can not change the rate of the aforementioned progress bar att
    module.Charged = VanuModuleManager.Charging(60, beam, player, module.Charged)
    player.Actor ! Damageable.MakeInvulnerable(VanuModuleBeamToken)
  }

  /**
   * The end of the process of transforming an unpowered Vanu module into a charged (powered) Vanu Module.
   * This does not indicate whether the process succeeded or failed,
   * merely that clean-up to the state of all associated participants to the process should occur.
   * @param module Vanu module to be charged
   * @param player player overseeing the Vanu module charge process;
   *               in general, should be the player who is currently carrying the module
   */
  private def stopChargingModule(module: VanuModule, player: Player): Unit = {
    zone.LocalEvents ! MessageEnvelope(zone.id, PlanetsideAttribute(player.GUID, 73, 0)) //undo charging pose
    player.Actor ! Damageable.MakeVulnerable(VanuModuleBeamToken)
    stopChargingModuleBasics(module)
  }

  /**
   * The end of the process of transforming an unpowered Vanu module into a charged (powered) Vanu Module.
   * Attempt to restore the previous module state before the charging process started.
   * If this process was started appropriately, the correct previous state will be maintained on the old charge state;
   * otherwise, set the module to being unpowered and
   * let the Vanu module lifecycle sort the appropriate state of the module.
   * This does not indicate whether the process succeeded or failed,
   * merely that clean-up to the state of all associated participants to the process should occur.
   * @param module Vanu module to be charged
   */
  private def stopChargingModuleBasics(module: VanuModule): Unit = {
    val newChargeState = module.Charged match {
      case state: VanuModuleManager.Charging => state.previousChargeState
      case _ => ModuleChargeState.NonPowered
    }
    module.Charged = newChargeState
  }

  /**
   * The end of the process of transforming an unpowered Vanu module into a charged (powered) Vanu Module.
   * This DOES indicate that the process succeeded BUT
   * the Vanu module must still have been involved with the process based on its module charge state.
   * @param module Vanu module to be charged
   * @param beam Vanu module core beam that is involved in the charge process
   * @param player player overseeing the Vanu module charge process;
   *               in general, should be the player who is currently carrying the module
   */
  private def chargeComplete(module: VanuModule, beam: VanuModuleBeam, player: Player): Unit = {
    val chargeState = module.Charged
    stopChargingModule(module, player)
    if (chargeState.isInstanceOf[VanuModuleManager.Charging]) {
      chargeModule(module)
    }
  }

  /**
   * Complete the process of charging a Vanu module.
   * @param module Vanu module to be charged
   */
  private def chargeModule(module: VanuModule): Unit = {
    module.Carrier match {
      case Some(player) =>
        chargeModuleHeldByPlayer(module, player)
      case None =>
        chargeModuleAlone(module)
    }
  }

  /**
   * Complete the process of charging a Vanu module.
   * The module is being carried,
   * so the carrying player must be made fully aware that the now-charged module is to be carried.
   * @param module Vanu module to be charged
   * @param player player overseeing the Vanu module charge process;
   *               in general, should be the player who is currently carrying the module
   */
  private def chargeModuleHeldByPlayer(module: VanuModule, player: Player): Unit = {
    log.info(s"${player.Name} has completed charging a ${module.DisplayFlagType.value} module!")
    chargeModuleBasics(module)
    val zoneid = zone.id
    val moduleGuid = module.GUID
    val playerPosition = player.Position
    module.Position = Vector3.Zero //spawn far out of sight
    val flagOcmPacket = displayModuleLogic.CreatePacket(module)
    module.Position = playerPosition
    zone.LocalEvents ! BundledEnvelope(
      MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModuleStabilized, playerPosition, 15, volume = 0.8f)),
      MessageEnvelope(zoneid, SendResponse(
        flagOcmPacket,
        ObjectAttachMessage(player.GUID, moduleGuid, Player.SpecialCarrySlot) /* charged module held by player */
      )),
      MessageEnvelope(player.Name, SendResponse(PlanetsideAttributeMessage(moduleGuid, 76, 1)))
    )
  }

  /**
   * Complete the process of charging a Vanu module.
   * Normally, an uncarried roaming module should never be charged but ...
   * @param module Vanu module to be charged
   */
  private def chargeModuleAlone(module: VanuModule): Unit = {
    log.info(s"A ${module.DisplayFlagType.value} module has been charged!")
    val zoneid = zone.id
    chargeModuleBasics(module)
    zone.LocalEvents ! BundledEnvelope(
      MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModuleStabilized, module.Position, 15, volume = 0.8f)),
      MessageEnvelope(zoneid, SendResponse(displayModuleLogic.CreatePacket(module)))
    )
  }

  /**
   * Complete the process of charging a Vanu module.
   * Set the appropriate charge state,
   * clear association with the origin spawner, if necessary,
   * and flag that the module will have it's roaming timer renewed if it should leave the zone in which it spawned.
   * Charging a module can undo an expiration state.
   * @see [[net.psforever.objects.zones.ZoneAware.Continent]]
   * @param module Vanu module to be charged
   */
  private def chargeModuleBasics(module: VanuModule): Unit = {
    val info = Config.app.game.caverns.modules.GetModuleInfo(zone.Number, VanuModule.GetType(module).value)
    module.SetRoamingTime(module.GetRoamingTime() + info.roamingTimeBoostAfterCharge)
    module.Continent = "spawnCavern" //roaming timer renewal flag
    module.Charged = ModuleChargeState.Charged
    VanuModuleNode.ThatSpawnedThis(module).ClearModule()
  }

  /**
   * Manipulate a Vanu module that is being held (common) and place it into a receptacle for a Vanu module.
   * The module will no longer count as roaming and the timer for that is cleared.
   * If this is the first time the module is being installed in a receptacle,
   * a one-time installation countdown will be set
   * and will persist until changes at the end of the module's lifecycle.
   * The faction who owns the receptacle gains system-wide acknowledgement that it owns the module.
   * This counts as a "risky action".
   * @param module Vanu module to be installed into the Vanu module receptacle
   * @param cradle receptacle for the Vanu module
   * @param player player overseeing the Vanu module installation;
   *               in general, should be the player who is currently carrying the module
   */
  private def installModuleIntoCradle(module: VanuModule, cradle: VanuModuleNode, player: Player): Unit = {
    cradle.CurrentFlag match {
      case Some(_) =>
        zone.LocalEvents ! MessageEnvelope(zone.id, SendResponse(ChatMsg(ChatMessageType.UNK_227, "@ReceptacleModuleAlreadyInstalled")))

      case None
        if FacilityHasModuleBenefit(cradle.Owner.asInstanceOf[Building], module.ValidFlagType) =>
        zone.LocalEvents ! MessageEnvelope(zone.id, SendResponse(ChatMsg(ChatMessageType.UNK_227, "@ReceptacleModuleAlreadyInstalled")))

      case None
        if module.Carrier.isEmpty =>
        installModuleIntoCradleIndependently(module, cradle)

      case None
        if succeedAtRiskyInstallation(module) && TryGiveFactionModuleOwnership(zone, player.Name, cradle.Faction, module.FlagFaction) =>
        installModuleIntoCradleAsCarrier(module, cradle, player)

      case _ => ()
    }
  }

  /**
   * Manipulate a Vanu module and place it into a receptacle for a Vanu module.
   * Oddly, the module is not being carried.
   * @param module Vanu module to be installed into the Vanu module receptacle
   * @param cradle receptacle for the Vanu module
   */
  private def installModuleIntoCradleIndependently(module: VanuModule, cradle: VanuModuleNode): Unit = {
    val moduleGuid = module.GUID
    val zone = cradle.Zone
    val owner = cradle.Owner.asInstanceOf[Building]
    val cradleFaction = cradle.Faction
    GiveFactionModuleOwnership(cradleFaction)
    SetModuleInstallationTime(zone.Number, module)
    module.SetRoamingTime(VanuModule.TimerOff) //deactivate
    module.Charged = ModuleChargeState.Charged
    module.Position = cradle.Position + FlagHoverHeight
    module.Orientation = cradle.Orientation
    module.Target = owner
    module.Faction = cradleFaction
    module.WhichSide = cradle.WhichSide
    module.Carrier = None
    cradle.CurrentFlag = module
    owner.Actor ! BuildingActor.AmenityStateChange(cradle)
    zone.LocalEvents ! MessageEnvelope(zone.id, SendResponse(ObjectAttachMessage(cradle.GUID, moduleGuid, 0)))
  }

  /**
   * Manipulate a Vanu module that is being held (common) and place it into a receptacle for a Vanu module.
   * @param module Vanu module to be installed into the Vanu module receptacle
   * @param cradle receptacle for the Vanu module
   * @param player player overseeing the Vanu module installation;
   *               in general, should be the player who is currently carrying the module
   */
  private def installModuleIntoCradleAsCarrier(module: VanuModule, cradle: VanuModuleNode, player: Player): Unit = {
    val playerName = player.Name
    val moduleGuid = module.GUID
    val zone = cradle.Zone
    val owner = cradle.Owner.asInstanceOf[Building]
    log.info(s"$playerName has installed a ${module.DisplayFlagType} module into a cradle of ${owner.Name}.")
    SetModuleInstallationTime(zone.Number, module)
    module.SetRoamingTime(VanuModule.TimerOff) //deactivate
    module.Charged = ModuleChargeState.Charged
    module.Position = cradle.Position + FlagHoverHeight
    module.Orientation = cradle.Orientation
    module.Target = owner
    module.Faction = cradle.Faction
    module.WhichSide = cradle.WhichSide
    module.Carrier = None
    player.Carrying = None
    cradle.CurrentFlag = module
    owner.Actor ! BuildingActor.AmenityStateChange(cradle)
    zone.LocalEvents ! BundledEnvelope(
      MessageEnvelope(zone.id, SendResponse(ObjectAttachMessage(cradle.GUID, moduleGuid, 0))),
      MessageEnvelope(playerName, LocalAction.PlayerDropsFlag(moduleGuid))
    )
  }

  /**
   * The Vanu module installed in the receptacle will break free from that receptacle and appear to hover above it.
   * No player is available is assume the role of carrier.
   * If the module receptacle is not a spawning cradle,
   * the module will no longer be considered owned by the faction that owns the receptacle.
   * @param cradle receptacle where the Vanu module was installed
   */
  private def freeModuleFromCradle(cradle: VanuModuleNode): Unit = {
    val zoneid = zone.id
    cradle.CurrentFlag match {
      case Some(module: VanuModule)
        if canHaveMoreRoamingModulesInZone(zoneid) =>
        log.info(s"The ${module.DisplayFlagType.value} module that was installed in ${cradle.Owner.asInstanceOf[Building].Name} has just popped out of its cradle!")
        val zone = cradle.Zone
        val flagPosition = cradle.Position + FlagHoverHeight
        val flagOrientation = cradle.Orientation
        val info = Config.app.game.caverns.modules.GetModuleInfo(zone.Number, VanuModule.GetType(module).value)
        module.SetRoamingTime(GetIdealRoamingTime(module, info.roamingTime))
        if (cradle.ValidFlagType != module.ValidFlagType) {
          RemoveModuleFromFactionOwnership(cradle.Faction)
        }
        cradle.CurrentFlag = None
        module.Target = Building.NoBuilding
        module.Position = flagPosition
        module.Orientation = flagOrientation
        zone.LocalEvents ! BundledEnvelope(
          MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModuleDrop, flagPosition, 15, volume = 0.8f)),
          MessageEnvelope(zoneid, SendResponse(
            ObjectDetachMessage(cradle.GUID, module.GUID, flagPosition, 0, 0, flagOrientation.z),
            displayModuleLogic.CreatePacket(module)
          ))
        )
        cradle.Owner.Actor ! BuildingActor.AmenityStateChange(cradle)
      case _ => ()
    }
  }

  /**
   * Vanu module performs a delayed clean-up if it is installed at the time of being "lost".
   * @param module Vanu module that is lost
   */
  private def moduleLostWhileInstalled(module: VanuModule): Unit = {
    if (module.isInstalled) {
      module.Charged = VanuModuleManager.Expiration(module.Charged.value, 0)
      expireTheModule(module)
    } else {
      startModuleCleanup(module)
    }
  }

  /**
   * When a cavern module facility's hack is complete,
   * and the facility has changed faction ownership,
   * all modules that were spawned by that facility that are still physically present in the cavern will be disposed of.
   * Roaming modules will explode immediately.
   * Installed modules, i.e., uncollected unpowered modules, will be deconstructed quietly.
   * @param facility cavern facility
   */
  private def moduleFacilityLost(facility: Building): Unit = {
    log.info(s"Module facility ${facility.Name} was hacked!  All of its Vanu modules are forfeit!")
    facility.PlayersInSOI.foreach(player =>
      zone.LocalEvents ! MessageEnvelope(
        player.Name,
        SendResponse(ChatMsg(ChatMessageType.UNK_227, "@ReceptacleBuildingHacked"))
      )
    )
    val (_compromisedModules, retainedModules) = trackedModules.partition(_.Owner eq facility)
    val (installedModules, roamingModules) = _compromisedModules.partition(_.isInstalled)
    trackedModules = retainedModules
    roamingModules.foreach { module =>
      module.Charged = VanuModuleManager.Expiration(module.Charged.value, 0)
      explodeModule(module)
    }
    installedModules.foreach(_.SetExpirationTime(durationTime = 0L))
  }

  /* vanu module spawn support functions */

  /**
   * Based off of a Vanu module spawning cradle,
   * construct a new Vanu module that will be installed into that cradle.
   * @param spawner target Vanu module spawning cradle
   */
  private def trySpawnModuleInCradle(spawner: VanuModuleNode): Unit = {
    spawner.CurrentFlag match {
      case None if CradleIsFunctionalStatus(spawner) =>
        val zone = spawner.Zone
        val module = new VanuModule(GlobalDefinitions.vanu_module, spawner.ValidFlagType)
        val position = spawner.Position + FlagHoverHeight
        val orientation = spawner.Orientation
        module.Zone = zone
        module.Position = position
        module.Orientation = orientation
        module.WhichSide = spawner.WhichSide
        module.Charged = VanuModuleManager.Demo
        TaskWorkflow.execute(RegistrationBeforeTask(zone, module, onSpawnBehaviors(spawner)))
      case _ => ()
    }
  }

  /**
   * Appropriately deal with a newly-spawned and registered Vanu module,
   * completing the cradle installation process.
   * @param cradle target Vanu module spawning cradle, curried
   * @param thisZone zone to which the Vanu module was registered
   * @param module newly-spawned and registered Vanu module
   */
  private def onSpawnBehaviors(
                                cradle: VanuModuleNode
                              )
                              (
                                thisZone: Zone,
                                module: VanuModule
                              ): Unit = {
    val zoneid = thisZone.id
    val owner = cradle.Owner.asInstanceOf[Building]
    module.Target = owner
    module.Faction = cradle.Faction
    cradle.CurrentFlag = module
    trackModule(module)
    thisZone.LocalEvents ! BundledEnvelope(
      MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.LLUMaterialize, module.Position, 15, volume = 0.8f)),
      MessageEnvelope(zoneid, GenericObjectAction(
        cradle.GUID,
        GenericObjectActionEnum.FlagSpawned.id
      )),
      MessageEnvelope(zoneid, SendResponse(displayModuleLogic.CreatePacket(module)))
    )
    thisZone.LocalEvents ! MessageEnvelope(zoneid, SendResponse(ObjectAttachMessage(cradle.GUID, module.GUID, 0)))
    log.debug(s"A ${module.ValidFlagType} was constructed in cradle #${cradle.GUID.guid}.")
  }

  /**
   * When a Vanu module is transported between zones, it must be registered to the new zone for proper introduction.
   * If the module does not enter the zone,
   * it will typically not be registered to any zone, appear spawned in any zone, and not be tracked by any zone
   * so it can be easily eliminated by ignoring its existence.
   * The downstream of this counts as a "risky action".
   * @param module roaming Vanu module that is considered "between zones"
   * @param player player who is responsible for accepting the Vanu module in the new zone (becomes its carrier)
   */
  private def newModuleInZone(module: VanuModule, player: Player): Unit = {
    if ((module.Charged.value || (module.Owner.Zone eq zone)) && canHaveMoreRoamingModulesInZone(player.Name)) {
      TaskWorkflow.execute(RegistrationBeforeTask(zone, module, onEntryBehavior))
    } else if (module.Carrier.contains(player)) {
      //module does not enter zone
      log.info(s"Player ${player.Name} attempted to add a new module to zone ${zone.id} but it was not allowed.")
      module.Carrier = None
      player.Carrying = None
      VanuModuleNode.ThatSpawnedThis(module).ClearModule()
    }
  }

  /**
   * Appropriately deal with a newly-spawned and registered Vanu module,
   * making certain it is acknowledged by the new zone and by any player who carried it between zones.
   * If this is the first time the module has been removed from its spawning zone, renew the roaming timer.
   * This counts as a "risky action" if the module is being carried.
   * @param thisZone zone to which the Vanu module was registered
   * @param module newly-spawned and registered Vanu module
   */
  private def onEntryBehavior(
                               thisZone: Zone,
                               module: VanuModule
                             ): Unit = {
    val zoneid = thisZone.id
    if (module.Continent.equals("spawnCavern")) {
      val info = Config.app.game.caverns.modules.GetModuleInfo(thisZone.Number, VanuModule.GetType(module).value)
      module.SetRoamingTime(info.roamingTimeRenewal)
    }
    module.Zone = zone
    trackModule(module)
    module.Carrier
      .map { carrier =>
        if (succeedAtRiskyAction(module)) {
          val zoneid = zone.id
          val flagCategory = module.ValidFlagType.category
          val flagNewPosition = carrier.Position + VanuModuleManager.FlagHoverHeight
          module.Carrier = Some(carrier)
          carrier.Carrying = Some(flagCategory)
          module.Position = flagNewPosition
          log.debug(s"The player $carrier.Name has transported a ${module.DisplayFlagType} into zone $zoneid.")
          displayModuleLogic.OnEntryBehaviorWithCarrier(zone, module, carrier)
          Some(carrier)
        } else {
          None
        }
      }
      .getOrElse {
        log.debug(s"A ${module.DisplayFlagType} has been transported into zone $zoneid.")
        displayModuleLogic.OnEntryBehaviorUncarried(zone, module)
      }
  }

  /* vanu module deconstruct support functions */

  /**
   * A general starting point for all Vanu module deconstruct activity.
   * If the module is installed in a cradle, disassociate it from the cradle before proceeding.
   * Otherwise, go to check if the module is being carried.
   * @param module Vanu module being deconstructed
   */
  private def startModuleCleanup(module: VanuModule): Unit = {
    VanuModuleNode
      .ThatContainsThis(module)
      .GetCradle
      .map { cradle =>
        tryDespawnModuleAssociatedWithCradle(cradle, module)
        cradle
      }
      .getOrElse(tryDespawnModuleIfCarried(module))
  }

  /**
   * A general starting point for Vanu module deconstruct activity related to receptacle installation.
   * The module to be deconstructed must be the same module installed in the cradle to proceed.
   * @param cradle Vanu module receptacle
   * @param module Vanu module being deconstructed
   */
  private def tryDespawnModuleAssociatedWithCradle(cradle: VanuModuleNode, module: VanuModule): Unit = {
    cradle.CurrentFlag match {
      case Some(flag) if flag eq module =>
        tryDespawnModuleAssociatedWithCradle(cradle)
      case _ =>
        tryDespawnModuleIfCarried(module)
    }
  }

  /**
   * A general starting point for Vanu module deconstruct activity related to receptacle installation.
   * If the receptacle is a spawner, do one thing.
   * If the receptacle is for properly installation and integration of benefits, do something else.
   * @param cradle Vanu module receptacle
   */
  private def tryDespawnModuleAssociatedWithCradle(cradle: VanuModuleNode): Unit = {
    cradle.CurrentFlag match {
      case Some(flag: VanuModule) if cradle.ValidFlagType == CarriableFlag.VanuModuleCradle =>
        tryDespawnModuleInstalledInCradle(cradle, flag)
      case Some(flag: VanuModule) =>
        tryDespawnModuleInstalledInNode(cradle, flag)
      case _ =>
        ()
    }
  }

  /**
   * A specific part of the Vanu module deconstruction activity related to receptacle installation.
   * The faction that possessed this cradle no longer possesses ownership of the module (that was installed).
   * @param cradle Vanu module receptacle
   * @param module Vanu module being deconstructed
   */
  private def tryDespawnModuleInstalledInCradle(cradle: VanuModuleNode, module: VanuModule): Unit = {
    RemoveModuleFromFactionOwnership(cradle.Faction)
    tryDespawnModuleInstalledInNode(cradle, module)
  }

  /**
   * A specific part of the Vanu module deconstruction activity related to receptacle installation.
   * @param cradle Vanu module receptacle
   * @param module Vanu module being deconstructed
   */
  private def tryDespawnModuleInstalledInNode(cradle: VanuModuleNode, module: VanuModule): Unit = {
    log.debug(s"Module #${module.GUID.guid} installed in cradle #${cradle.GUID.guid} has been deconstructed.")
    val cradleOwner = cradle.Owner
    cradle.CurrentFlag = None
    cradleOwner.Actor ! BuildingActor.AmenityStateChange(cradle)
    tryDespawnModule(module)
  }

  /**
   * A specific part of the Vanu module deconstruction activity related to being carried by a player.
   * Since the ultimate goal is deconstruction of the module,
   * not being carried is not an issue,
   * and the specific changes to the module can be skipped if it really isn't being carried.
   * @param module Vanu module being deconstructed
   */
  private def tryDespawnModuleIfCarried(module: VanuModule): Unit = {
    module.Carrier match {
      case Some(carrier) =>
        module.Carrier = None
        carrier.Carrying = None
        module.Position = carrier.Position + FlagHoverHeight
        carrier.Zone.AvatarEvents ! MessageEnvelope(carrier.Name, LocalAction.PlayerDropsFlag(module.GUID))
      case None => ()
        log.debug(s"Module #${module.GUID.guid} has been deconstructed.")
    }
    tryDespawnModule(module)
  }

  /**
   * A specific part of the Vanu module deconstruction activity;
   * the final part of the Vanu module deconstruction activity.
   * No reason left to instaklled, carry, track, time, render, or keep registered the module.
   * Just let it go.
   * @param module Vanu module being deconstructed
   */
  private def tryDespawnModule(module: VanuModule): Unit = {
    val zone = module.Zone
    val zoneid = zone.id
    untrackModule(module)
    module.SetRoamingTime(VanuModule.TimerOff)
    module.SetExpirationTime(VanuModule.TimerOff)
    if (module.Destroyed) {
      zone.LocalEvents ! MessageEnvelope(zoneid, ObjectDelete(module.GUID))
    } else {
      zone.LocalEvents ! BundledEnvelope(
        MessageEnvelope(zoneid, LocalAction.TriggerSound(TriggeredSound.ModuleExpiration, module.Position, unk=20, volume=0.8000001f)),
        MessageEnvelope(zoneid, ObjectDelete(module.GUID))
      )
    }
    TaskWorkflow.execute(GUIDTask.unregisterObject(zone.GUID, module))
  }
}
