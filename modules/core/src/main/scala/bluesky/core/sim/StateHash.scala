package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ StaticMap, Tile }
import scala.annotation.switch
import scala.collection.immutable.{ BitSet, IntMap }

/** Pure, deterministic 64-bit hashing for `GameState` (desync detection) and `GameRules` (match handshake).
  *
  * Mixes in one whole value at a time, in strict ascending `IntMap` / `BitSet` order, with a SplitMix64 finalizer.
  * Local mutation is strictly confined to the private `Hasher` inside `compute` / `rulesHash`.
  */
object StateHash:
  private inline val InitialHash = 0xcbf29ce484222325L
  private inline val FoldShift = 32
  private inline val MixShift1 = 30
  private inline val MixShift2 = 27
  private inline val MixShift3 = 31
  private inline val MixMul1 = 0xbf58476d1ce4e5b9L
  private inline val MixMul2 = 0x94d049bb133111ebL
  private inline val NoneTag = 0
  private inline val SomeTag = 1
  private inline val SectionPlayers = 1
  private inline val SectionEntities = 2
  private inline val SectionVitals = 3
  private inline val SectionVelocities = 4
  private inline val SectionOrders = 5
  private inline val SectionCombat = 6
  private inline val SectionProjectiles = 7
  private inline val SectionResources = 8
  private inline val SectionHarvesters = 9
  private inline val SectionProducers = 10
  private inline val SectionConstruction = 11
  private inline val SectionDynamicBlocked = 12
  private inline val SectionUnitSpecs = 13
  private inline val SectionMap = 14
  private inline val SectionCargo = 15
  private inline val SectionRememberedBuildings = 16

  /** Computes a deterministic 64-bit hash of all authoritative fields in `GameState`. */
  def compute(state: GameState): Long =
    val h: Hasher = Hasher()
    h.long(state.tick.value)
    h.long(state.rng.state)
    h.int(state.nextEntityId.value)
    h.matchOutcome(state.outcome)

    h.int(SectionPlayers)
    h.intMap(state.players): (id, p) =>
      h.int(id)
      h.int(p.id.value)
      h.int(p.minerals)
      h.int(p.gas)
      h.int(p.supplyUsed)
      h.int(p.supplyCap)
      h.int(p.buildingCount)

    h.int(SectionEntities)
    h.intMap(state.entities): (id, e) =>
      h.int(id)
      h.entityBase(e)

    h.int(SectionVitals)
    h.intMap(state.vitals): (id, v) =>
      h.int(id)
      h.vitals(v)

    h.int(SectionVelocities)
    h.intMap(state.velocities): (id, vel) =>
      h.int(id)
      h.vec2(vel)

    h.int(SectionOrders)
    h.intMap(state.orders): (id, q) =>
      h.int(id)
      h.int(q.orders.size)
      q.orders.foreach(h.unitOrder)
      h.int(q.blockedTicks)

    h.int(SectionCombat)
    h.intMap(state.combat): (id, c) =>
      h.int(id)
      h.int(c.cooldownTicks)
      h.optionInt(c.targetId.map(_.value))

    h.int(SectionProjectiles)
    h.intMap(state.projectiles): (id, p) =>
      h.int(id)
      h.int(p.id.value)
      h.int(p.owner.value)
      h.vec2(p.position)
      h.vec2(p.targetPos)
      h.optionInt(p.targetId.map(_.value))
      h.fixed(p.speed)
      h.fixed(p.damage)
      h.fixed(p.splashRadius)

    h.int(SectionResources)
    h.intMap(state.resources): (id, r) =>
      h.int(id)
      h.resourceKind(r.kind)
      h.int(r.remaining)
      h.optionInt(r.refineryId.map(_.value))

    h.int(SectionHarvesters)
    h.intMap(state.harvesters): (id, hs) =>
      h.int(id)
      h.int(hs.resourceId.value)
      h.optionInt(hs.dropoffId.map(_.value))
      h.int(hs.stage.tag)
      (hs.stage.tag: @switch) match
        case HarvestStage.MovingToResourceTag => ()
        case HarvestStage.GatheringTag        =>
          h.int(hs.stage.asInstanceOf[HarvestStage.Gathering].ticksRemaining)
        case HarvestStage.ReturningToDropoffTag => ()
        case HarvestStage.WaitingTag            =>
          h.long(hs.stage.asInstanceOf[HarvestStage.Waiting].since.value)
        case other => throw IllegalStateException(s"Unhandled HarvestStage tag: $other")

    h.int(SectionCargo)
    h.intMap(state.cargo): (id, cargo) =>
      h.int(id)
      h.resourceKind(cargo.kind)
      h.int(cargo.amount)

    h.int(SectionProducers)
    h.intMap(state.producers): (id, pq) =>
      h.int(id)
      h.int(pq.items.size)
      pq.items.foreach: item =>
        h.int(item.unitKind.value)
        h.int(item.ticksRemaining)
        h.int(item.totalTicks)
      pq.rallyPoint match
        case None      => h.int(NoneTag)
        case Some(pos) =>
          h.int(SomeTag)
          h.vec2(pos)
      h.int(pq.rallyOrders.size)
      pq.rallyOrders.foreach(h.unitOrder)

    h.int(SectionConstruction)
    h.intMap(state.underConstruction): (id, cs) =>
      h.int(id)
      h.construction(cs)

    h.int(SectionDynamicBlocked)
    h.bitSet(state.dynamicBlocked)

    h.int(SectionRememberedBuildings)
    h.intMap(state.rememberedBuildings): (playerId, buildings) =>
      h.int(playerId)
      h.intMap(buildings): (id, remembered) =>
        h.int(id)
        h.entityBase(remembered.base)
        h.vitals(remembered.vitals)
        remembered.construction match
          case None     => h.int(NoneTag)
          case Some(cs) =>
            h.int(SomeTag)
            h.construction(cs)

    h.finish
  end compute

  /** Computes a deterministic 64-bit hash of `GameRules` (`UnitSpec` table + `StaticMap`). */
  def rulesHash(rules: GameRules): Long =
    val h: Hasher = Hasher()
    h.int(SectionUnitSpecs)
    h.intMap(rules.unitSpecs): (id, spec) =>
      h.int(id)
      h.int(spec.kind.value)
      h.string(spec.name)
      h.fixed(spec.maxHp)
      h.fixed(spec.moveSpeed)
      h.fixed(spec.radius)
      h.int(spec.supplyCost)
      h.int(spec.layer.tag)
      h.int(spec.mineralCost)
      h.int(spec.gasCost)
      h.int(spec.buildTicks)
      h.int(spec.supplyProvided)
      h.int(spec.footprintTiles)
      h.bool(spec.isDropoff)
      h.bool(spec.isWorker)
      h.bool(spec.isRefinery)
      h.int(spec.constructionStyle.tag)
      h.int(spec.prerequisites.size)
      spec.prerequisites.foreach(k => h.int(k.value))
      h.int(spec.trainableKinds.size)
      spec.trainableKinds.foreach(k => h.int(k.value))
      spec.weapon match
        case None    => h.int(NoneTag)
        case Some(w) =>
          h.int(SomeTag)
          h.fixed(w.damage)
          h.fixed(w.range)
          h.int(w.cooldownTicks)
          h.fixed(w.projectileSpeed)
          h.fixed(w.splashRadius)
          h.fixed(w.acquisitionRange)
      h.fixed(spec.sightRange)
      h.int(spec.visionElevationBonus)

    h.int(SectionMap)
    h.staticMap(rules.map)
    h.finish
  end rulesHash

  private final class Hasher:
    private var acc: Long = InitialHash

    def int(value: Int): Unit = long(value.toLong)

    // The multiplication only carries changes to higher bits, so the high half is folded back into the low half.
    def long(value: Long): Unit =
      val mixed: Long = (acc ^ value) * MixMul1
      acc = mixed ^ (mixed >>> FoldShift)
    end long

    def bool(value: Boolean): Unit =
      int(if value then 1 else 0)
    end bool

    def string(value: String): Unit = int(value.hashCode)

    def fixed(value: Fixed): Unit = long(value.raw)

    def vec2(value: Vec2): Unit =
      fixed(value.x)
      fixed(value.y)
    end vec2

    def tileCoord(coord: TileCoord): Unit =
      int(coord.x)
      int(coord.y)
    end tileCoord

    def transform(t: Transform): Unit =
      vec2(t.position)
      fixed(t.facing)
      fixed(t.radius)
    end transform

    def entityBase(base: EntityBase): Unit =
      int(base.kind.value)
      int(base.owner.value)
      transform(base.transform)
    end entityBase

    def vitals(value: Vitals): Unit =
      fixed(value.hp)
      fixed(value.maxHp)
    end vitals

    def construction(state: ConstructionState): Unit =
      int(state.ticksRemaining)
      int(state.totalTicks)
      tileCoord(state.anchor)
      optionInt(state.builderId.map(_.value))
    end construction

    def optionInt(opt: Option[Int]): Unit =
      opt match
        case None    => int(NoneTag)
        case Some(v) =>
          int(SomeTag)
          int(v)
    end optionInt

    def resourceKind(kind: ResourceKind): Unit = int(kind.tag)

    /** `Ongoing` / `Won(p)` hash exactly like the former `Option[PlayerId]` (`None` / `Some(p)`) encoding. */
    def matchOutcome(outcome: MatchOutcome): Unit =
      int(outcome.tag)
      (outcome.tag: @switch) match
        case MatchOutcome.OngoingTag => ()
        case MatchOutcome.WonTag     => int(outcome.asInstanceOf[MatchOutcome.Won].winner.value)
        case MatchOutcome.DrawTag    => ()
        case other                   => throw IllegalStateException(s"Unhandled MatchOutcome tag: $other")
    end matchOutcome

    def unitOrder(order: UnitOrder): Unit =
      int(order.tag)
      (order.tag: @switch) match
        case UnitOrder.StopTag   => ()
        case UnitOrder.MoveToTag =>
          vec2(order.asInstanceOf[UnitOrder.MoveTo].target)
        case UnitOrder.AttackTag =>
          int(order.asInstanceOf[UnitOrder.Attack].targetId.value)
        case UnitOrder.AttackMoveTag =>
          vec2(order.asInstanceOf[UnitOrder.AttackMove].target)
        case UnitOrder.GatherTag =>
          int(order.asInstanceOf[UnitOrder.Gather].resourceId.value)
        case UnitOrder.BuildTag =>
          val b: UnitOrder.Build = order.asInstanceOf[UnitOrder.Build]
          int(b.buildingKind.value)
          tileCoord(b.anchor)
        case UnitOrder.HoldPositionTag => ()
        case UnitOrder.PatrolTag       =>
          val p: UnitOrder.Patrol = order.asInstanceOf[UnitOrder.Patrol]
          vec2(p.target)
          p.returnPoint match
            case None         => int(NoneTag)
            case Some(origin) =>
              int(SomeTag)
              vec2(origin)
        case UnitOrder.ConstructTag =>
          int(order.asInstanceOf[UnitOrder.Construct].buildingId.value)
        case other =>
          throw IllegalStateException(s"Unhandled UnitOrder tag: $other")
    end unitOrder

    def intMap[A](table: IntMap[A])(f: (Int, A) => Unit): Unit =
      int(table.size)
      table.foreachEntry(f)
    end intMap

    def bitSet(bits: BitSet): Unit =
      int(bits.size)
      bits.foreach(int)
    end bitSet

    def staticMap(map: StaticMap): Unit =
      int(map.width)
      int(map.height)
      var i: Int = 0
      val len: Int = map.tiles.length
      while i < len do
        val tile: Tile = map.tiles(i)
        int(tile.terrain.tag)
        int(tile.elevation)
        i += 1
    end staticMap

    def finish: Long =
      var z: Long = acc
      z = (z ^ (z >>> MixShift1)) * MixMul1
      z = (z ^ (z >>> MixShift2)) * MixMul2
      z ^ (z >>> MixShift3)
    end finish

  end Hasher

end StateHash
