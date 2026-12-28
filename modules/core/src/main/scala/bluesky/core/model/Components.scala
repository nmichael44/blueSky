package bluesky.core.model

import bluesky.core.math.{ Fixed, Vec2 }

enum MovementLayer(val tag: Int) derives CanEqual:
  case Ground extends MovementLayer(MovementLayer.GroundTag)
  case Air extends MovementLayer(MovementLayer.AirTag)
end MovementLayer

object MovementLayer:
  inline val GroundTag = 0
  inline val AirTag = 1
end MovementLayer

final case class Transform(
  position: Vec2,
  facing: Fixed,
  radius: Fixed,
)

final case class EntityBase(
  spec: UnitSpec,
  owner: PlayerId,
  transform: Transform,
):
  def kind: UnitKindId = spec.kind
end EntityBase

final case class Vitals(
  hp: Fixed,
  maxHp: Fixed,
):
  def isAlive: Boolean = hp > Fixed.Zero

  def applyDamage(amount: Fixed): Vitals =
    val clampedDamage: Fixed = Fixed.max(Fixed.Zero, amount)
    val remaining: Fixed = Fixed.max(Fixed.Zero, hp - clampedDamage)
    copy(hp = remaining)
  end applyDamage
end Vitals

enum UnitOrder(val tag: Int):
  case Stop extends UnitOrder(UnitOrder.StopTag)
  case MoveTo(target: Vec2) extends UnitOrder(UnitOrder.MoveToTag)
  case Attack(targetId: EntityId) extends UnitOrder(UnitOrder.AttackTag)
  case AttackMove(target: Vec2) extends UnitOrder(UnitOrder.AttackMoveTag)
  case Gather(resourceId: EntityId) extends UnitOrder(UnitOrder.GatherTag)

  /** Walk to the site and start the building there. It is already paid for: only `PlaceBuilding` may give this order,
    * and `Reducer` refunds it when it is dropped.
    */
  case Build(buildingKind: UnitKindId, anchor: TileCoord) extends UnitOrder(UnitOrder.BuildTag)
  case HoldPosition extends UnitOrder(UnitOrder.HoldPositionTag)
  case Patrol(target: Vec2, returnPoint: Option[Vec2] = None) extends UnitOrder(UnitOrder.PatrolTag)

  /** Work on a building that has been started, until it is finished. */
  case Construct(buildingId: EntityId) extends UnitOrder(UnitOrder.ConstructTag)
end UnitOrder

object UnitOrder:
  inline val StopTag = 0
  inline val MoveToTag = 1
  inline val AttackTag = 2
  inline val AttackMoveTag = 3
  inline val GatherTag = 4
  inline val BuildTag = 5
  inline val HoldPositionTag = 6
  inline val PatrolTag = 7
  inline val ConstructTag = 8
end UnitOrder

final case class WeaponSpec(
  damage: Fixed,
  range: Fixed,
  cooldownTicks: Int,
  projectileSpeed: Fixed = Fixed.Zero,
  splashRadius: Fixed = Fixed.Zero,
  acquisitionRange: Fixed = Fixed.fromInt(7),
) derives CanEqual:
  def isProjectile: Boolean = projectileSpeed.isPositive
  def hasSplash: Boolean = splashRadius.isPositive
end WeaponSpec

final case class CombatState(
  cooldownTicks: Int,
  targetId: Option[EntityId],
)

object CombatState:
  private inline val ReadyCooldown = 0
  val Ready: CombatState = CombatState(ReadyCooldown, None)
end CombatState

final case class Projectile(
  id: EntityId,
  owner: PlayerId,
  position: Vec2,
  targetPos: Vec2,
  targetId: Option[EntityId],
  speed: Fixed,
  damage: Fixed,
  splashRadius: Fixed,
)

/** The orders of a unit. `blockedTicks` counts for how many ticks in a row units that hold their position have kept it
  * from following the first one.
  */
final case class OrderQueue(orders: Vector[UnitOrder], blockedTicks: Int):
  def current: Option[UnitOrder] = orders.headOption
  def isEmpty: Boolean = orders.isEmpty
  def enqueue(order: UnitOrder): OrderQueue = copy(orders = orders :+ order)
  def replace(order: UnitOrder): OrderQueue = OrderQueue(Vector(order))
  def replaceHead(order: UnitOrder): OrderQueue =
    if orders.isEmpty then OrderQueue(Vector(order))
    else OrderQueue(orders.updated(0, order))
  end replaceHead
  def pop: OrderQueue =
    if orders.isEmpty then this else OrderQueue(orders.tail)
  end pop

  /** The `Build` orders that are in this queue but not in `next`. */
  def buildsMissingFrom(next: OrderQueue): Vector[UnitOrder.Build] =
    if !orders.exists(_.tag == UnitOrder.BuildTag) then Vector.empty
    else orders.diff(next.orders).collect { case build: UnitOrder.Build => build }
  end buildsMissingFrom
end OrderQueue

object OrderQueue:
  def apply(orders: Vector[UnitOrder]): OrderQueue = OrderQueue(orders, blockedTicks = 0)

  val Empty: OrderQueue = OrderQueue(Vector.empty)
end OrderQueue

enum ResourceKind(val tag: Int) derives CanEqual:
  case Minerals extends ResourceKind(ResourceKind.MineralsTag)
  case Gas extends ResourceKind(ResourceKind.GasTag)
end ResourceKind

object ResourceKind:
  inline val MineralsTag = 0
  inline val GasTag = 1
end ResourceKind

/** A mineral patch or geyser. `refineryId` is the refinery standing on a geyser, finished or not. */
final case class ResourceNode(
  kind: ResourceKind,
  remaining: Int,
  refineryId: Option[EntityId],
):
  def isDepleted: Boolean = remaining <= 0

  def extract(amount: Int): (Int, ResourceNode) =
    val taken: Int = math.min(remaining, math.max(0, amount))
    (taken, copy(remaining = remaining - taken))
  end extract
end ResourceNode

enum HarvestStage(val tag: Int):
  case MovingToResource extends HarvestStage(HarvestStage.MovingToResourceTag)
  case Gathering(ticksRemaining: Int) extends HarvestStage(HarvestStage.GatheringTag)
  case ReturningToDropoff extends HarvestStage(HarvestStage.ReturningToDropoffTag)

  /** Standing at a busy node since tick `since`; whoever has waited longest gets the node next. */
  case Waiting(since: Tick) extends HarvestStage(HarvestStage.WaitingTag)
end HarvestStage

object HarvestStage:
  inline val MovingToResourceTag = 0
  inline val GatheringTag = 1
  inline val ReturningToDropoffTag = 2
  inline val WaitingTag = 3
end HarvestStage

/** Resources a worker carries. Kept apart from `HarvesterState` so cargo survives orders that end harvesting. */
final case class Cargo(
  kind: ResourceKind,
  amount: Int,
) derives CanEqual

final case class HarvesterState(
  resourceId: EntityId,
  dropoffId: Option[EntityId],
  stage: HarvestStage,
  dropoffVersion: Int,
)

final case class ProductionItem(
  unitKind: UnitKindId,
  ticksRemaining: Int,
  totalTicks: Int,
)

final case class ProductionQueue(
  items: Vector[ProductionItem],
  rallyPoint: Option[Vec2],
  rallyOrders: Vector[UnitOrder] = Vector.empty,
):
  def isEmpty: Boolean = items.isEmpty
  def enqueue(item: ProductionItem): ProductionQueue = copy(items = items :+ item)

  /** Drops the item at `index`, or returns `this` unchanged when `index` is out of range. */
  def removeAt(index: Int): ProductionQueue =
    if index < 0 || index >= items.size then this
    else copy(items = items.patch(index, Nil, 1))
  end removeAt
  def withRally(point: Option[Vec2], orders: Vector[UnitOrder]): ProductionQueue =
    copy(rallyPoint = point, rallyOrders = orders)
end ProductionQueue

object ProductionQueue:
  val Empty: ProductionQueue = ProductionQueue(Vector.empty, None, Vector.empty)
end ProductionQueue

/** What a building needs from the worker that starts it. */
enum ConstructionStyle(val tag: Int) derives CanEqual:
  /** A worker has to stay and work on the building until it is finished (SC2 Terran). */
  case BuilderStays extends ConstructionStyle(ConstructionStyle.BuilderStaysTag)

  /** The worker only starts the building, which then finishes by itself (SC2 Protoss). */
  case BuilderLeaves extends ConstructionStyle(ConstructionStyle.BuilderLeavesTag)
end ConstructionStyle

object ConstructionStyle:
  inline val BuilderStaysTag = 0
  inline val BuilderLeavesTag = 1
end ConstructionStyle

/** Progress of an unfinished building. `builderId` is the worker on the job, if any; without one, a building with
  * `ConstructionStyle.BuilderStays` is paused.
  */
final case class ConstructionState(
  ticksRemaining: Int,
  totalTicks: Int,
  anchor: TileCoord,
  builderId: Option[EntityId],
)

/** An enemy building the way a player last saw it. It may have changed or be gone since then. */
final case class RememberedBuilding(
  base: EntityBase,
  vitals: Vitals,
  construction: Option[ConstructionState],
)

final case class PlayerState(
  id: PlayerId,
  minerals: Int,
  gas: Int,
  supplyUsed: Int,
  supplyCap: Int,
  buildingCount: Int,
):
  def addSupplyUsed(delta: Int): PlayerState =
    val next: Int = supplyUsed + delta
    if next < 0 then
      throw IllegalArgumentException(
        s"Player ${id.value} supplyUsed went negative: $supplyUsed + $delta = $next",
      )
    copy(supplyUsed = next)
  end addSupplyUsed

  def addSupplyCap(delta: Int): PlayerState =
    val next: Int = supplyCap + delta
    if next < 0 then
      throw IllegalArgumentException(
        s"Player ${id.value} supplyCap went negative: $supplyCap + $delta = $next",
      )
    copy(supplyCap = next)
  end addSupplyCap

  def addBuildingCount(delta: Int): PlayerState =
    val next: Int = buildingCount + delta
    if next < 0 then
      throw IllegalArgumentException(
        s"Player ${id.value} buildingCount went negative: $buildingCount + $delta = $next",
      )
    copy(buildingCount = next)
  end addBuildingCount

  def adjustCounts(supplyUsedDelta: Int, supplyCapDelta: Int, buildingDelta: Int): PlayerState =
    val nextSupplyUsed: Int = supplyUsed + supplyUsedDelta
    val nextSupplyCap: Int = supplyCap + supplyCapDelta
    val nextBuildingCount: Int = buildingCount + buildingDelta
    if nextSupplyUsed < 0 || nextSupplyCap < 0 || nextBuildingCount < 0 then
      throw IllegalArgumentException(
        s"Player ${id.value} counts went negative: " +
          s"supplyUsed=$nextSupplyUsed, supplyCap=$nextSupplyCap, buildingCount=$nextBuildingCount",
      )
    copy(supplyUsed = nextSupplyUsed, supplyCap = nextSupplyCap, buildingCount = nextBuildingCount)
  end adjustCounts

  def addResources(mineralsDelta: Int, gasDelta: Int): PlayerState =
    val nextMinerals: Int = minerals + mineralsDelta
    val nextGas: Int = gas + gasDelta
    if nextMinerals < 0 || nextGas < 0 then
      throw IllegalArgumentException(
        s"Player ${id.value} resources went negative: minerals=$nextMinerals, gas=$nextGas",
      )
    copy(minerals = nextMinerals, gas = nextGas)
  end addResources

  def canAfford(mineralCost: Int, gasCost: Int): Boolean =
    minerals >= mineralCost && gas >= gasCost
  end canAfford

  def hasSupplyFor(supplyCost: Int): Boolean =
    supplyUsed + supplyCost <= supplyCap
  end hasSupplyFor
end PlayerState
