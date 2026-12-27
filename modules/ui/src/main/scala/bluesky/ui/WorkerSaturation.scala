package bluesky.ui

import bluesky.core.math.Fixed
import bluesky.core.model.*
import bluesky.core.util.VectorConcat
import scala.collection.immutable.IntMap

/** Saturation state of a Command Base's mineral line or a Refinery's gas geyser. */
enum SaturationLevel(val tag: Int) derives CanEqual:
  case Under extends SaturationLevel(SaturationLevel.UnderTag)
  case Optimal extends SaturationLevel(SaturationLevel.OptimalTag)
  case Over extends SaturationLevel(SaturationLevel.OverTag)
end SaturationLevel

object SaturationLevel:
  inline val UnderTag = 0
  inline val OptimalTag = 1
  inline val OverTag = 2
end SaturationLevel

/** Screen-space worker saturation counter displayed above a completed Command Base or Refinery. */
final case class SaturationBadge(
  buildingId: EntityId,
  assigned: Int,
  optimal: Int,
  screenX: Double,
  screenY: Double,
):
  def level: SaturationLevel =
    if assigned < optimal then SaturationLevel.Under
    else if assigned == optimal then SaturationLevel.Optimal
    else SaturationLevel.Over
  end level

  def label: String = s"$assigned/$optimal"
end SaturationBadge

/** Pure computation of worker saturation counters for the controlled player's Command Bases and Refineries. */
object WorkerSaturation:
  inline val OptimalWorkersPerPatch = 2
  inline val OptimalWorkersPerGeyser = 3
  inline val MineralBaseRadiusTiles = 12

  private val MineralBaseRadiusSq: Fixed = Fixed.fromInt(MineralBaseRadiusTiles).squared

  /** Computes overhead saturation badges for all completed Command Bases (minerals) and Refineries (gas) owned by
    * `player`, in deterministic `EntityId` order.
    */
  def badgesFor(
    state: GameState,
    player: PlayerId,
    camera: Camera,
    spriteKinds: IntMap[SpriteKind],
    terrain: TerrainHeight = TerrainHeight.Flat,
  ): Vector[SaturationBadge] =
    val workersByNode: IntMap[Int] = countWorkersByNode(state, player)
    val baseBadges: Vector[SaturationBadge] =
      commandBaseBadges(state, player, camera, spriteKinds, workersByNode, terrain)
    val refineryBadges: Vector[SaturationBadge] =
      gasRefineryBadges(state, player, camera, spriteKinds, workersByNode, terrain)
    VectorConcat.concat(baseBadges, refineryBadges)
  end badgesFor

  private def countWorkersByNode(state: GameState, player: PlayerId): IntMap[Int] =
    state.harvesters.foldLeft(IntMap.empty[Int]):
      case (acc, (rawWorkerId, harvester)) =>
        if state.entities.get(rawWorkerId).exists(_.owner == player) then
          val nodeKey: Int = harvester.resourceId.value
          acc.updated(nodeKey, acc.getOrElse(nodeKey, 0) + 1)
        else acc
  end countWorkersByNode

  private def commandBaseBadges(
    state: GameState,
    player: PlayerId,
    camera: Camera,
    spriteKinds: IntMap[SpriteKind],
    workersByNode: IntMap[Int],
    terrain: TerrainHeight,
  ): Vector[SaturationBadge] =
    val completedBases: Vector[(EntityId, EntityBase)] =
      state.dropoffs
        .getOrElse(player.value, Vector.empty)
        .flatMap(id => state.entityOf(id).map(id -> _))

    if completedBases.isEmpty then Vector.empty
    else
      var optimalByBase: IntMap[Int] = IntMap.empty
      var assignedByBase: IntMap[Int] = IntMap.empty

      state.resources.foreach: (rawNodeId, node) =>
        if node.kind == ResourceKind.Minerals && !node.isDepleted then
          state.entities.get(rawNodeId).foreach: resBase =>
            nearestDropoff(resBase, completedBases).foreach: dropoffId =>
              val key: Int = dropoffId.value
              optimalByBase = optimalByBase.updated(key, optimalByBase.getOrElse(key, 0) + OptimalWorkersPerPatch)
              val workers: Int = workersByNode.getOrElse(rawNodeId, 0)
              if workers > 0 then
                assignedByBase = assignedByBase.updated(key, assignedByBase.getOrElse(key, 0) + workers)

      completedBases.flatMap: (baseId, base) =>
        val assigned: Int = assignedByBase.getOrElse(baseId.value, 0)
        val optimal: Int = optimalByBase.getOrElse(baseId.value, 0)
        if optimal > 0 || assigned > 0 then
          Some(projectBadge(baseId, base, assigned, optimal, camera, spriteKinds, terrain))
        else None
  end commandBaseBadges

  private def gasRefineryBadges(
    state: GameState,
    player: PlayerId,
    camera: Camera,
    spriteKinds: IntMap[SpriteKind],
    workersByNode: IntMap[Int],
    terrain: TerrainHeight,
  ): Vector[SaturationBadge] =
    val badges = Vector.newBuilder[SaturationBadge]
    state.resources.foreach: (rawGeyserId, node) =>
      if node.kind == ResourceKind.Gas && !node.isDepleted then
        node.refineryId.foreach: refineryId =>
          if !state.underConstruction.contains(refineryId.value) then
            state.entityOf(refineryId).foreach: refineryBase =>
              if refineryBase.owner == player then
                val assigned: Int = workersByNode.getOrElse(rawGeyserId, 0)
                badges += projectBadge(
                  refineryId,
                  refineryBase,
                  assigned,
                  OptimalWorkersPerGeyser,
                  camera,
                  spriteKinds,
                  terrain,
                )
    badges.result()
  end gasRefineryBadges

  private def nearestDropoff(
    resBase: EntityBase,
    dropoffs: Vector[(EntityId, EntityBase)],
  ): Option[EntityId] =
    var bestId: Option[EntityId] = None
    var bestDistSq: Fixed = Fixed.MaxValue
    dropoffs.foreach: (dropoffId, dropoffBase) =>
      val distSq: Fixed = resBase.transform.position.distanceSquaredTo(dropoffBase.transform.position)
      if distSq <= MineralBaseRadiusSq && distSq < bestDistSq then
        bestDistSq = distSq
        bestId = Some(dropoffId)
    bestId
  end nearestDropoff

  private def projectBadge(
    buildingId: EntityId,
    base: EntityBase,
    assigned: Int,
    optimal: Int,
    camera: Camera,
    spriteKinds: IntMap[SpriteKind],
    terrain: TerrainHeight,
  ): SaturationBadge =
    val kind: SpriteKind = SpriteKind.require(spriteKinds, base.kind)
    val wx: Double = base.transform.position.x.toDouble
    val wy: Double = base.transform.position.y.toDouble
    val wz: Double = terrain.heightAt(wx, wy) + BodyHeight.top(base, kind)
    val at: ScreenPoint = camera.project(wx, wy, wz)
    SaturationBadge(buildingId, assigned, optimal, at.x, at.y)
  end projectBadge

end WorkerSaturation
