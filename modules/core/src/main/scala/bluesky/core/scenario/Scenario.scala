package bluesky.core.scenario

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.sim.*
import scala.collection.immutable.IntMap

/** Pure, deterministic match blueprint defining terrain, unit specs, starting state, and base anchors. */
trait Scenario:
  def id: String
  def name: String
  def maxPlayers: Int
  def theme: MapTheme = MapTheme.FrontierCanyon
  def landmarks: Vector[MapLandmark] = Vector.empty
  def rules: GameRules
  def rulesHash: Long
  def basePositions: IntMap[Vec2]
  def buildInitialState(seed: Long): GameState

  /** Returns the starting base position for `playerId`, falling back to the map center. */
  final def homeBaseFor(playerId: PlayerId): Vec2 =
    basePositions.getOrElse(
      playerId.value,
      Vec2.fromInts(rules.map.width / Scenario.HalfDivisor, rules.map.height / Scenario.HalfDivisor),
    )
  end homeBaseFor
end Scenario

object Scenario:
  inline val DefaultSeed = 2026L
  private inline val HalfDivisor = 2

  /** Builds a ready-to-play `GameState` from initial spawns and per-player opening mineral targets. */
  def buildMatchState(
    seed: Long,
    players: Vector[PlayerState],
    initialSpawns: Vector[PlayerCommand],
    openingGatherTargets: Vector[(PlayerId, Vec2)],
    rules: GameRules,
  ): GameState =
    val empty: GameState = GameState.initial(seed = seed, players = players)
    val (spawnDeltas, _) = CommandPhase.run(empty, initialSpawns, rules)
    val (withUnits, _) = Reducer.applyDeltas(empty, spawnDeltas, rules)
    val openingOrders: Vector[PlayerCommand] =
      openingGatherTargets.map((player, targetPos) => openingGather(withUnits, player, targetPos))
    val (orderDeltas, _) = CommandPhase.run(withUnits, openingOrders, rules)
    val (withOrders, _) = Reducer.applyDeltas(withUnits, orderDeltas, rules)
    val (spatialDeltas, _) = SpatialPhase.run(withOrders, rules)
    val (withSpatial, _) = Reducer.applyDeltas(withOrders, spatialDeltas, rules)
    val (visionDeltas, _) = VisionPhase.run(withSpatial, rules)
    val (readyState, _) = Reducer.applyDeltas(withSpatial, visionDeltas, rules)
    readyState
  end buildMatchState

  /** Sends every starting worker of `player` to the mineral patch at `targetPos` so they fan out, as SC2 does. */
  private def openingGather(state: GameState, player: PlayerId, targetPos: Vec2): PlayerCommand =
    val patchId: EntityId = state.resources.keysIterator
      .map(EntityId(_))
      .find(id => state.entityOf(id).exists(_.transform.position == targetPos))
      .getOrElse(throw IllegalStateException(s"No opening mineral patch for player ${player.value}"))
    val workerIds: Vector[EntityId] = state.entities.iterator
      .collect:
        case (rawId, base) if base.owner == player && base.spec.isWorker => EntityId(rawId)
      .toVector
    PlayerCommand(
      Tick.Zero,
      player,
      CommandPayload.IssueOrder(workerIds, UnitOrder.Gather(patchId), queued = false),
    )
  end openingGather
end Scenario

/** Pure registry mapping wire `scenarioId` strings to deterministic `Scenario` blueprints. */
object ScenarioRegistry:
  val Default: Scenario = EmeraldAtoll
  val All: Vector[Scenario] = Vector(EmeraldAtoll, ObsidianCaldera, FrostpeakFjord, Skirmish160x160, Skirmish80x56)

  private val byId: Map[String, Scenario] = All.iterator.map(s => s.id -> s).toMap

  def find(id: String): Option[Scenario] = byId.get(id)

  val availableIds: Vector[String] = All.map(_.id)
end ScenarioRegistry
