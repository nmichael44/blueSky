package bluesky.core.model

import bluesky.core.math.{ Fixed, Vec2 }

enum MovementLayer(val tag: Int) derives CanEqual:
  case Ground extends MovementLayer(MovementLayer.TagGround)
  case Air extends MovementLayer(MovementLayer.TagAir)
end MovementLayer

object MovementLayer:
  inline val TagGround = 0
  inline val TagAir = 1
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
  case Stop extends UnitOrder(UnitOrder.TagStop)
  case MoveTo(target: Vec2) extends UnitOrder(UnitOrder.TagMoveTo)
  case Attack(targetId: EntityId) extends UnitOrder(UnitOrder.TagAttack)
  case AttackMove(target: Vec2) extends UnitOrder(UnitOrder.TagAttackMove)
  case Gather(resourceId: EntityId) extends UnitOrder(UnitOrder.TagGather)
  case Build(buildingKind: UnitKindId, anchor: TileCoord) extends UnitOrder(UnitOrder.TagBuild)
  case HoldPosition extends UnitOrder(UnitOrder.TagHoldPosition)
  case Patrol(target: Vec2, returnPoint: Option[Vec2] = None) extends UnitOrder(UnitOrder.TagPatrol)
end UnitOrder

object UnitOrder:
  inline val TagStop = 0
  inline val TagMoveTo = 1
  inline val TagAttack = 2
  inline val TagAttackMove = 3
  inline val TagGather = 4
  inline val TagBuild = 5
  inline val TagHoldPosition = 6
  inline val TagPatrol = 7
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

final case class OrderQueue(orders: Vector[UnitOrder]):
  def current: Option[UnitOrder] = orders.headOption
  def isEmpty: Boolean = orders.isEmpty
  def enqueue(order: UnitOrder): OrderQueue = OrderQueue(orders :+ order)
  def replace(order: UnitOrder): OrderQueue = OrderQueue(Vector(order))
  def replaceHead(order: UnitOrder): OrderQueue =
    if orders.isEmpty then OrderQueue(Vector(order))
    else OrderQueue(orders.updated(0, order))
  end replaceHead
  def pop: OrderQueue =
    if orders.isEmpty then this else OrderQueue(orders.tail)
  end pop
end OrderQueue

object OrderQueue:
  val Empty: OrderQueue = OrderQueue(Vector.empty)
end OrderQueue

enum ResourceKind(val tag: Int) derives CanEqual:
  case Minerals extends ResourceKind(ResourceKind.TagMinerals)
  case Gas extends ResourceKind(ResourceKind.TagGas)
end ResourceKind

object ResourceKind:
  inline val TagMinerals = 0
  inline val TagGas = 1
end ResourceKind

final case class ResourceNode(
  kind: ResourceKind,
  remaining: Int,
):
  private inline val ZeroAmount = 0

  def isDepleted: Boolean = remaining <= ZeroAmount

  def extract(amount: Int): (Int, ResourceNode) =
    val taken: Int = math.min(remaining, math.max(ZeroAmount, amount))
    (taken, copy(remaining = remaining - taken))
  end extract
end ResourceNode

enum HarvestStage(val tag: Int):
  case MovingToResource extends HarvestStage(HarvestStage.TagMovingToResource)
  case Gathering(ticksRemaining: Int) extends HarvestStage(HarvestStage.TagGathering)
  case ReturningToDropoff extends HarvestStage(HarvestStage.TagReturningToDropoff)
end HarvestStage

object HarvestStage:
  inline val TagMovingToResource = 0
  inline val TagGathering = 1
  inline val TagReturningToDropoff = 2
end HarvestStage

final case class HarvesterState(
  resourceId: EntityId,
  dropoffId: Option[EntityId],
  carryingKind: Option[ResourceKind],
  carryingAmount: Int,
  stage: HarvestStage,
  dropoffVersion: Int = HarvesterState.UncachedDropoffVersion,
)

object HarvesterState:
  inline val UncachedDropoffVersion = -1
end HarvesterState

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
  def withRally(point: Option[Vec2], orders: Vector[UnitOrder]): ProductionQueue =
    copy(rallyPoint = point, rallyOrders = orders)
end ProductionQueue

object ProductionQueue:
  val Empty: ProductionQueue = ProductionQueue(Vector.empty, None, Vector.empty)
end ProductionQueue

final case class ConstructionState(
  ticksRemaining: Int,
  totalTicks: Int,
  anchor: TileCoord,
  builderId: Option[EntityId],
)

final case class PlayerState(
  id: PlayerId,
  minerals: Int,
  gas: Int,
  supplyUsed: Int,
  supplyCap: Int,
):
  private inline val MinZero = 0

  def addSupplyUsed(delta: Int): PlayerState =
    copy(supplyUsed = math.max(MinZero, supplyUsed + delta))
  end addSupplyUsed

  def addSupplyCap(delta: Int): PlayerState =
    copy(supplyCap = math.max(MinZero, supplyCap + delta))
  end addSupplyCap

  def addResources(mineralsDelta: Int, gasDelta: Int): PlayerState =
    copy(
      minerals = math.max(MinZero, minerals + mineralsDelta),
      gas = math.max(MinZero, gas + gasDelta),
    )
  end addResources

  def canAfford(mineralCost: Int, gasCost: Int): Boolean =
    minerals >= mineralCost && gas >= gasCost
  end canAfford

  def hasSupplyFor(supplyCost: Int): Boolean =
    supplyCost <= MinZero || (supplyUsed + supplyCost <= supplyCap)
  end hasSupplyFor
end PlayerState
