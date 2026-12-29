package bluesky.core.model

import bluesky.core.math.{ DeterministicRng, Vec2 }
import bluesky.core.util.IntMapOps.*
import bluesky.core.world.{ FlowFieldCache, NearbyEntities, SpatialGrid, VisionGrid }
import scala.collection.immutable.{ BitSet, IntMap }

/** Immutable simulation world state using Hybrid ECS backed by deterministic `IntMap`s. */
final case class GameState(
  tick: Tick,
  rng: DeterministicRng,
  nextEntityId: EntityId,
  dropoffVersion: Int,
  players: IntMap[PlayerState],
  entities: IntMap[EntityBase],
  vitals: IntMap[Vitals],
  velocities: IntMap[Vec2],
  orders: IntMap[OrderQueue],
  combat: IntMap[CombatState],
  projectiles: IntMap[Projectile],
  resources: IntMap[ResourceNode],
  harvesters: IntMap[HarvesterState],
  cargo: IntMap[Cargo],
  producers: IntMap[ProductionQueue],
  underConstruction: IntMap[ConstructionState],
  dropoffs: IntMap[Vector[EntityId]],
  buildings: IntMap[Vector[EntityId]],
  dynamicBlocked: BitSet,
  spatialGrid: SpatialGrid,
  fogOfWar: IntMap[VisionGrid],
  rememberedBuildings: IntMap[IntMap[RememberedBuilding]],
  outcome: MatchOutcome,
  flowFieldCaches: IntMap[FlowFieldCache],
) derives CanEqual:
  /** Finds the entities around a point. It follows from `spatialGrid` and `entities`, and is built on first use. */
  lazy val nearby: NearbyEntities = NearbyEntities.of(spatialGrid, entities)

  def entityCount: Int = entities.size
  def playerOf(id: PlayerId): Option[PlayerState] = players.get(id.value)
  def entityOf(id: EntityId): Option[EntityBase] = entities.get(id.value)

  /** Returns true if `owner` has at least one completed structure of `kind` (for Tech Tree checks). */
  def hasCompletedBuilding(owner: PlayerId, kind: UnitKindId): Boolean =
    entities.exists: (rawId, base) =>
      base.owner == owner && base.kind == kind && !underConstruction.hasKey(rawId)
  end hasCompletedBuilding

  /** Whether workers of `player` can harvest from this node: it has not run out and, if it is a geyser, a completed
    * refinery of `player` stands on it.
    */
  def isHarvestableBy(player: PlayerId, nodeId: EntityId): Boolean =
    resources.get(nodeId.value).exists: node =>
      !node.isDepleted && (
        node.kind == ResourceKind.Minerals ||
          node.refineryId.exists: refineryId =>
            !underConstruction.hasKey(refineryId.value) && entityOf(refineryId).exists(_.owner == player)
      )
  end isHarvestableBy

  /** Whether the worker is at work on a building. It then ignores all orders except halting and queued ones. */
  def isConstructing(workerId: EntityId): Boolean =
    orders.get(workerId.value).flatMap(_.current) match
      case Some(UnitOrder.Construct(buildingId)) =>
        underConstruction.get(buildingId.value).exists(_.builderId.contains(workerId))
      case _ => false
  end isConstructing

  /** Whether `player` has an unfinished building here that waits for a worker. */
  def isPausedConstruction(player: PlayerId, buildingId: EntityId): Boolean =
    underConstruction.get(buildingId.value).exists(_.builderId.isEmpty) &&
      entityOf(buildingId).exists: base =>
        base.owner == player && base.spec.constructionStyle == ConstructionStyle.BuilderStays
  end isPausedConstruction
end GameState

object GameState:
  def initial(seed: Long, players: Vector[PlayerState]): GameState =
    val playerTable: IntMap[PlayerState] =
      players.foldLeft(IntMap.empty[PlayerState]): (acc, player) =>
        acc.updated(player.id.value, player)
    GameState(
      tick = Tick.Zero,
      rng = DeterministicRng.fromSeed(seed),
      nextEntityId = EntityId.First,
      dropoffVersion = 0,
      players = playerTable,
      entities = IntMap.empty,
      vitals = IntMap.empty,
      velocities = IntMap.empty,
      orders = IntMap.empty,
      combat = IntMap.empty,
      projectiles = IntMap.empty,
      resources = IntMap.empty,
      harvesters = IntMap.empty,
      cargo = IntMap.empty,
      producers = IntMap.empty,
      underConstruction = IntMap.empty,
      dropoffs = IntMap.empty,
      buildings = IntMap.empty,
      dynamicBlocked = BitSet.empty,
      spatialGrid = SpatialGrid.Empty,
      fogOfWar = IntMap.empty,
      rememberedBuildings = IntMap.empty,
      outcome = MatchOutcome.Ongoing,
      flowFieldCaches = IntMap.empty,
    )
  end initial
end GameState
