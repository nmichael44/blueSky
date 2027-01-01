package bluesky.ui

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.sim.GameEvent
import bluesky.engine.NetworkStatus
import scala.annotation.switch

/** How a unit answers an order. */
enum OrderTone(val tag: Int) derives CanEqual:
  case Move extends OrderTone(OrderTone.MoveTag)
  case Attack extends OrderTone(OrderTone.AttackTag)

  /** Only for workers: gathering and returning cargo. */
  case Work extends OrderTone(OrderTone.WorkTag)

  /** Only for workers: starting or resuming a building. */
  case Build extends OrderTone(OrderTone.BuildTag)
end OrderTone

object OrderTone:
  inline val MoveTag = 0
  inline val AttackTag = 1
  inline val WorkTag = 2
  inline val BuildTag = 3

  def of(order: UnitOrder): OrderTone =
    (order.tag: @switch) match
      case UnitOrder.AttackTag | UnitOrder.AttackMoveTag => OrderTone.Attack
      case UnitOrder.GatherTag                           => OrderTone.Work
      case UnitOrder.BuildTag | UnitOrder.ConstructTag   => OrderTone.Build
      case _                                             => OrderTone.Move
  end of
end OrderTone

/** Decides when the game speaks to `player`, from game events, state changes and the player's own input. Lines go to
  * `say`; `AnnouncerQueue` and the audio output decide how they share the time.
  *
  * The client receives the events of all players, so nothing here may tell what an enemy does.
  */
final class VoiceDirector(player: PlayerId, say: VoiceLine => Unit):
  import VoiceDirector.*

  private var battles: Vector[Battle] = Vector.empty
  private var cancelledBuildings: Set[EntityId] = Set.empty
  private var minedOutAreas: Vector[Vec2] = Vector.empty
  private var supplyBlockedAt: Option[Long] = None
  private var isMatchOver: Boolean = false
  private var saidWorkersIdle: Boolean = false
  private var previousState: Option[GameState] = None
  private var networkProblem: Option[VoiceLine] = None
  private var wasWaiting: Boolean = false
  private var saidWaitingAt: Option[Long] = None
  private var lastSelected: Set[EntityId] = Set.empty
  private var lastSelectedAt: Long = 0L
  private var repeatedClicks: Int = 0

  /** @param isOnScreen whether the player is looking at a point of the map, and so needs no alarm for it */
  def onEvent(event: GameEvent, nowNanos: Long, isOnScreen: Vec2 => Boolean): Unit =
    if !isMatchOver then
      (event.tag: @switch) match
        case GameEvent.EntityDamagedTag =>
          val e: GameEvent.EntityDamaged = event.asInstanceOf[GameEvent.EntityDamaged]
          if e.owner == player && e.attacker != player && !e.attacker.isNeutral then
            onHit(e.kind, e.position, nowNanos, isOnScreen)
        case GameEvent.ConstructionCancelledTag =>
          cancelledBuildings += event.asInstanceOf[GameEvent.ConstructionCancelled].buildingId
        case GameEvent.EntityDestroyedTag =>
          val e: GameEvent.EntityDestroyed = event.asInstanceOf[GameEvent.EntityDestroyed]
          val isCancelled: Boolean = cancelledBuildings.contains(e.entityId)
          cancelledBuildings -= e.entityId
          if e.owner == player && !isCancelled && VoiceLine.ofUnit(e.kind).isEmpty then say(VoiceLine.BuildingLost)
        case GameEvent.BuildingCompletedTag =>
          if event.asInstanceOf[GameEvent.BuildingCompleted].owner == player then say(VoiceLine.BuildingComplete)
        case GameEvent.EntitySpawnedTag =>
          val e: GameEvent.EntitySpawned = event.asInstanceOf[GameEvent.EntitySpawned]
          if e.owner == player then VoiceLine.ofUnit(e.kind).foreach(voice => say(voice.ready))
        case GameEvent.SupplyBlockedTag =>
          if event.asInstanceOf[GameEvent.SupplyBlocked].playerId == player then
            // The event repeats on every tick, so only speak when there was none for a while.
            if supplyBlockedAt.forall(nowNanos - _ > SupplyBlockedGapNanos) then say(VoiceLine.SupplyBlocked)
            supplyBlockedAt = Some(nowNanos)
        case GameEvent.ResourceDepletedTag =>
          val e: GameEvent.ResourceDepleted = event.asInstanceOf[GameEvent.ResourceDepleted]
          if e.playerId == player then
            if e.kind == ResourceKind.Gas then say(VoiceLine.GeyserDepleted)
            else if !minedOutAreas.exists(isNear(_, e.position, MineralLineTiles)) then
              minedOutAreas = minedOutAreas :+ e.position
              say(VoiceLine.MineralsDepleted)
        case GameEvent.InsufficientResourcesTag =>
          val e: GameEvent.InsufficientResources = event.asInstanceOf[GameEvent.InsufficientResources]
          if e.playerId == player then
            say(if e.kind == ResourceKind.Gas then VoiceLine.NotEnoughGas else VoiceLine.NotEnoughMinerals)
        case GameEvent.TechPrerequisiteMissingTag =>
          if event.asInstanceOf[GameEvent.TechPrerequisiteMissing].playerId == player then
            say(VoiceLine.BuildingRequired)
        case GameEvent.PlacementBlockedTag =>
          val e: GameEvent.PlacementBlocked = event.asInstanceOf[GameEvent.PlacementBlocked]
          if e.playerId == player then
            say(if e.refused then VoiceLine.CannotBuildHere else VoiceLine.ConstructionFailed)
        case GameEvent.SiteUnreachableTag =>
          val e: GameEvent.SiteUnreachable = event.asInstanceOf[GameEvent.SiteUnreachable]
          if e.playerId == player then
            say(if e.refused then VoiceLine.SiteUnreachable else VoiceLine.ConstructionFailed)
        case GameEvent.MatchEndedTag =>
          MatchBanner
            .forOutcome(event.asInstanceOf[GameEvent.MatchEnded].outcome, player)
            .foreach: banner =>
              isMatchOver = true
              say(resultLine(banner.tone))
        case _ => ()
  end onEvent

  /** Notices what no event tells. Call it every frame with the latest state. */
  def onState(state: GameState): Unit =
    if !previousState.exists(_ eq state) then
      if !isMatchOver then
        previousState.foreach: before =>
          if lostBuilder(before, state) then say(VoiceLine.ConstructionPaused)
          if !saidWorkersIdle && ranOutOfMinerals(before, state) then
            saidWorkersIdle = true
            say(VoiceLine.WorkersIdle)
      previousState = Some(state)
  end onState

  /** @param isWaiting whether the game has been standing still for long enough to tell the player */
  def onNetwork(status: Option[NetworkStatus], isWaiting: Boolean, nowNanos: Long): Unit =
    val problem: Option[VoiceLine] = status.flatMap: current =>
      (current.tag: @switch) match
        case NetworkStatus.DisconnectedTag => Some(VoiceLine.ConnectionLost)
        case NetworkStatus.DesyncedTag     => Some(VoiceLine.GamesDiverged)
        case _                             => None
    if !isMatchOver then
      if problem != networkProblem then problem.foreach(say)
      if isWaiting && !wasWaiting && saidWaitingAt.forall(nowNanos - _ > WaitingGapNanos) then
        saidWaitingAt = Some(nowNanos)
        say(VoiceLine.WaitingForPlayer)
    networkProblem = problem
    wasWaiting = isWaiting
  end onNetwork

  /** The player selected something. A unit that is clicked over and over gets annoyed. */
  def onSelect(selected: Set[EntityId], state: GameState, nowNanos: Long): Unit =
    val isRepeated: Boolean =
      selected.size == 1 && selected == lastSelected && nowNanos - lastSelectedAt <= RepeatedClickNanos
    repeatedClicks = if isRepeated then (repeatedClicks + 1) % (PatientClicks + AnnoyedClicks) else 0
    lastSelected = selected
    lastSelectedAt = nowNanos
    speaker(ownUnits(selected, state), workersOnly = false).foreach: voice =>
      say(if repeatedClicks >= PatientClicks then voice.annoyed else voice.select)
  end onSelect

  /** The player gave the selected units an order. Buildings do not answer. */
  def onOrder(tone: OrderTone, selected: Set[EntityId], state: GameState, queued: Boolean): Unit =
    val units: Vector[(EntityId, EntityBase)] = ownUnits(selected, state)
    val free: Vector[(EntityId, EntityBase)] =
      if queued then units else units.filterNot((id, _) => state.isConstructing(id))
    if free.isEmpty then
      if units.nonEmpty then say(VoiceLine.WorkerBusy)
    else
      (tone.tag: @switch) match
        case OrderTone.MoveTag   => speaker(free, workersOnly = false).foreach(voice => say(voice.move))
        case OrderTone.AttackTag => speaker(free, workersOnly = false).foreach(voice => say(voice.attack))
        case OrderTone.WorkTag   =>
          speaker(free, workersOnly = true)
            .orElse(speaker(free, workersOnly = false))
            .foreach(voice => say(voice.move))
        case OrderTone.BuildTag =>
          if free.exists((_, base) => base.spec.isWorker) then say(VoiceLine.WorkerBuild)
        case other => throw IllegalStateException(s"Unhandled OrderTone tag: $other")
  end onOrder

  private def onHit(kind: UnitKindId, position: Vec2, nowNanos: Long, isOnScreen: Vec2 => Boolean): Unit =
    battles = battles.filter(battle => nowNanos - battle.lastHitNanos <= BattleEndNanos)
    val index: Int = battles.indexWhere(battle => isNear(battle.center, position, BattleReachTiles))
    val battle: Battle = if index >= 0 then battles(index) else Battle(position, nowNanos, NoAlarm)
    val isSoldier: Boolean = kind != UnitKinds.Worker && VoiceLine.ofUnit(kind).isDefined
    val level: Int = if isSoldier then ArmyAlarm else BaseAlarm
    val isAlarming: Boolean = level > battle.alarm && !isOnScreen(position)
    if isAlarming then
      say(
        if isSoldier then VoiceLine.ArmyUnderAttack
        else if kind == UnitKinds.Worker then VoiceLine.WorkersUnderAttack
        else VoiceLine.BaseUnderAttack,
      )
    val updated: Battle = battle.copy(lastHitNanos = nowNanos, alarm = if isAlarming then level else battle.alarm)
    battles = if index >= 0 then battles.updated(index, updated) else battles :+ updated
  end onHit

  private def lostBuilder(before: GameState, now: GameState): Boolean =
    before.underConstruction.exists: (rawId, construction) =>
      construction.builderId.exists(builder => !now.entities.contains(builder.value)) &&
        now.isPausedConstruction(player, EntityId(rawId))
  end lostBuilder

  private def ranOutOfMinerals(before: GameState, now: GameState): Boolean =
    before.harvesters.size > now.harvesters.size &&
      !now.resources.exists((_, node) => node.kind == ResourceKind.Minerals) &&
      before.harvesters.keysIterator.exists: rawId =>
        !now.harvesters.contains(rawId) && now.entities.get(rawId).exists(_.owner == player) &&
          now.orders.get(rawId).forall(_.isEmpty)
  end ranOutOfMinerals

  private def ownUnits(selected: Set[EntityId], state: GameState): Vector[(EntityId, EntityBase)] =
    selected.toVector.flatMap: id =>
      state.entityOf(id).filter(base => base.owner == player && !base.spec.isBuilding).map(id -> _)
  end ownUnits

  /** The one that answers for a group. Unit kinds are numbered from the humblest to the most impressive. */
  private def speaker(units: Vector[(EntityId, EntityBase)], workersOnly: Boolean): Option[UnitVoice] =
    units.iterator
      .map((_, base) => base)
      .filter(base => !workersOnly || base.spec.isWorker)
      .maxByOption(_.kind.value)
      .flatMap(base => VoiceLine.ofUnit(base.kind))
  end speaker

end VoiceDirector

object VoiceDirector:
  // One alarm per battle, by the rules of Age of Empires 2: the 20x20 tiles around the first hit, until nobody was hit
  // there for 10 seconds.
  private inline val BattleReachTiles = 10.0
  private inline val BattleEndNanos = 10_000_000_000L
  private inline val NoAlarm = 0
  private inline val ArmyAlarm = 1
  private inline val BaseAlarm = 2

  private inline val MineralLineTiles = 12.0
  private inline val SupplyBlockedGapNanos = 3_000_000_000L
  private inline val WaitingGapNanos = 20_000_000_000L
  private inline val RepeatedClickNanos = 2_000_000_000L
  private inline val PatientClicks = 4
  private inline val AnnoyedClicks = 3

  /** @param alarm the most urgent alarm given for this battle so far */
  private final case class Battle(center: Vec2, lastHitNanos: Long, alarm: Int)

  private def isNear(a: Vec2, b: Vec2, tiles: Double): Boolean = (a.x - b.x).abs.toDouble <= tiles &&
    (a.y - b.y).abs.toDouble <= tiles
  end isNear

  private def resultLine(tone: BannerTone): VoiceLine =
    (tone.tag: @switch) match
      case BannerTone.VictoryTag => VoiceLine.Victory
      case BannerTone.DefeatTag  => VoiceLine.Defeat
      case BannerTone.DrawTag    => VoiceLine.Draw
      case other                 => throw IllegalStateException(s"Unhandled BannerTone tag: $other")
  end resultLine

end VoiceDirector
